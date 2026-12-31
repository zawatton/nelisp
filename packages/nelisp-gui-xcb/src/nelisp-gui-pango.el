;;; nelisp-gui-pango.el --- Cairo/Pango consumer of shared glyph matrices -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
(require 'nelisp-gui-xcb)
(eval-when-compile
  ;; A stale compiled macro file would expand to helpers that no longer exist.
  (let ((load-prefer-newer t))
    (require 'nelisp-gui-xcb-macros)))
(require 'emacs-redisplay)
(require 'emacs-window)
(require 'emacs-frame-pixels)
(require 'emacs-cc-fontset-1)

(declare-function emacs-font-ffi-fontconfig-match
                  "emacs-font-ffi" (family foundry charcode))
(declare-function emacs-font-ffi--pattern-string
                  "emacs-font-ffi" (pattern property))
(declare-function emacs-font-ffi-available-p "emacs-font-ffi" ())
(declare-function emacs-cc-xfaces-1--set-attribute "emacs-cc-xfaces-1"
                  (face attr value &optional frame))
(declare-function emacs-font-ffi--address "emacs-font-ffi" (owner))
(declare-function emacs-font-ffi--fc-call
                  "emacs-font-ffi" (func result arguments &rest args))
(declare-function emacs-font-ffi--cstring "emacs-font-ffi" (string))
(defvar nelisp-gui-frontend--redisplay)
(declare-function ptr-call "ext:nelisp-runtime")
(declare-function ptr-call-typed "ext:nelisp-runtime")
(declare-function ptr-read-u64 "ext:nelisp-runtime")
(declare-function ptr-write-bytes "ext:nelisp-runtime")
(declare-function ptr-write-u8 "ext:nelisp-runtime")
(declare-function ptr-write-u32 "ext:nelisp-runtime")
(declare-function ptr-write-u64 "ext:nelisp-runtime")
(declare-function nelisp-gui-scrollbar--bounds "nelisp-gui-scrollbar" (window))
(declare-function nelisp-gui-scrollbar--enabled-p "nelisp-gui-scrollbar" (frame))
(defvar nelisp-gui-scrollbar--widgets)
(defvar nelisp-gui-pango-cell-width 12)
(defvar nelisp-gui-pango-line-height 28)
(defvar nelisp-gui-pango-font-size (* 113.0 (/ 4.0 30.0)))
(defvar nelisp-gui-pango-font "monospace")
(defvar nelisp-gui-pango-foreground '(0 0 0))
(defvar nelisp-gui-pango-background '(255 255 255))
(defvar nelisp-gui-pango-cursor-color '(0 0 0))
(defvar nelisp-gui-pango-dpi 96)
(defvar nelisp-gui-pango-baseline 22)
(defvar nelisp-gui-pango-fringe 8)
(defvar nelisp-gui-pango-left-fringe 8)
(defvar nelisp-gui-pango-right-fringe 8)
(defvar nelisp-gui-pango-margin 0)
(defvar nelisp-gui-pango--cells nil)
(defvar nelisp-gui-pango--rows nil)
(defvar nelisp-gui-pango--font-height-cache (make-hash-table :test #'equal))
(defvar nelisp-gui-pango--font-width-cache (make-hash-table :test #'equal))
(defvar nelisp-gui-pango--font-info-cache (make-hash-table :test #'equal))
(defvar nelisp-gui-pango--fontconfig-family-cache (make-hash-table :test #'equal))
(defvar nelisp-gui-pango--cjk-font-candidate-cache (make-hash-table :test #'equal))
(defvar nelisp-gui-pango--cjk-fontconfig-enumeration-cache
  (make-hash-table :test #'equal))
(defvar nelisp-gui-pango--cjk-explicit-candidate-cache
  (make-hash-table :test #'equal))
(defvar nelisp-gui-pango--cjk-glyph-advance-cache (make-hash-table :test #'equal))
(defvar nelisp-gui-pango--cjk-native-font-cache (make-hash-table :test #'equal))
(defvar nelisp-gui-pango--fontconfig-cjk-object-set nil)
(defvar nelisp-gui-pango--fontconfig-cjk-initialized nil)
(defvar nelisp-gui-pango--frame-fontset-rules-cache (make-hash-table :test #'eq))
(defvar nelisp-gui-pango--window-font-height-cache (make-hash-table :test #'eq))
(defvar nelisp-gui-pango--row-y-offset nil)
(defvar nelisp-gui-pango--current-row-height nil)
(defvar nelisp-gui-pango--mode-line-run nil)
(defvar nelisp-gui-pango--box-span nil
  "Pixel (LEFT . RIGHT) of the mode line being painted, or nil.
Its runs share one box, so vertical box lines belong to these edges only.")
(defvar nelisp-gui-pango-diagnose-families nil
  "When non-nil, inspect actual Pango font fallback runs during shaping.")
(defvar nelisp-gui-pango--font-family-run-cache (make-hash-table :test #'equal))

(defvar nelisp-gui-pango--body-y-offset 0
  "Physical correction from rounded window rows to exact top chrome pixels.")
(defvar nelisp-gui-pango--cells-dirty t)
(defvar nelisp-gui-pango--rows-shifted nil)
(declare-function emacs-window-builtins--shift-hit-rows "emacs-window-builtins")
(declare-function emacs-window-builtins--preflight-mini-window "emacs-window-builtins")
(defvar nelisp-gui-pango--row-inset 0)
(defvar nelisp-gui-pango--region nil)
(defvar nelisp-gui-pango--row-pos-delta 0)
(defvar nelisp-gui-pango--row-input nil)
(defvar nelisp-gui-pango--row-cleared nil)
(defvar nelisp-gui-pango--cursor-restore-shape nil)
(defvar nelisp-gui-pango--number-label-context nil
  "Current buffer and point-line context for cursor-only gutter painting.")
(defvar nelisp-gui-pango--configured nil)
(defvar nelisp-gui-pango--realized-font-size nil)
(defvar nelisp-gui-pango--realized-family nil)
(defvar nelisp-gui-pango--default-monospace-p nil
  "Whether the active default font came from the generic monospace family.")
(defvar nelisp-gui-pango--published-font-name nil)
(defvar nelisp-gui-pango--requested-font-settings nil)
(defvar nelisp-gui-pango--font-weight 400)
(defvar nelisp-gui-pango--font-style 0)
(defvar nelisp-gui-pango--font-refreshing nil)
(defvar nelisp-gui-pango--keep-frame-pixels nil)
(defvar nelisp-gui-pango--painting-frame nil
  "Shared frame currently being painted, without changing selected-frame.")

(defun nelisp-gui-pango--current-frame ()
  "Return the frame being painted or the GUI's selected frame."
  (or nelisp-gui-pango--painting-frame (emacs-frame-selected-frame)))

(defun nelisp-gui-pango--frame-fontset-rules (frame)
  "Return FRAME's fontset rules for either frame representation."
  (if (and (fboundp 'emacs-frame-p) (emacs-frame-p frame))
      (emacs-frame-frame-parameter
       frame emacs-cc-fontset-1--frame-parameter)
    (emacs-cc-fontset-1--frame-rules frame)))

(defun nelisp-gui-pango--cached-frame-fontset-rules (frame)
  "Return FRAME's fontset rules, refreshed by the fontset change hook."
  (let ((cached (gethash frame nelisp-gui-pango--frame-fontset-rules-cache :missing)))
    (if (not (eq cached :missing)) cached
      (let ((rules (nelisp-gui-pango--frame-fontset-rules frame)))
        (puthash frame rules nelisp-gui-pango--frame-fontset-rules-cache)
        rules))))

(defun nelisp-gui-pango--frame-internal-border-width (frame)
  "Return FRAME's effective child/internal border in pixels."
  (if (emacs-frame-frame-parameter frame 'parent-frame)
      (max 0
           (or (emacs-frame-frame-parameter frame 'child-frame-border-width)
               (emacs-frame-frame-parameter frame 'internal-border-width)
               0))
    0))
(defvar nelisp-gui-pango--native-find-font nil)
(defvar nelisp-gui-pango--native-list-fonts nil)
(defvar nelisp-gui-pango--native-x-list-fonts nil)
(defvar nelisp-gui-pango--native-x-family-fonts nil)
(defvar nelisp-gui-pango--native-fontset-info nil)
(defvar nelisp-gui-pango--native-query-fontset nil)
(defvar nelisp-gui-pango--native-fontset-list nil)
(defvar nelisp-gui-pango--native-font-get nil)
(defvar nelisp-gui-pango--native-set-face-attribute nil)
(defvar nelisp-gui-pango--native-set-frame-font nil)
(defvar nelisp-gui-pango--color-cache nil)
(defvar nelisp-gui-pango-force-paint t)
(defvar nelisp-gui-pango--trace-runs-shaped 0)
(defvar nelisp-gui-pango--trace-paint-start nil)
(defvar nelisp-gui-pango--trace-fields nil)
(defvar nelisp-gui-pango--trace-preflight-start nil)
(defvar nelisp-gui-pango--startup-font-realizations 0)
(defvar nelisp-gui-pango--startup-fontset-rules nil)
(defvar nelisp-gui-pango--startup-window-setup-start nil)
(defvar nelisp-gui-pango--startup-matrix-start nil)
(defvar nelisp-gui-pango--matrix-fingerprints nil
  "Renderer-keyed matrix fingerprints used to skip clean Pango row walks.")

(defun nelisp-gui-pango--trace-cursor-number-fallback (reason)
  "Record one cursor-number block fallback and REASON when tracing.
REASON is a short symbol so trace output stays compact and value-free."
  (let ((fields nelisp-gui-pango--trace-fields))
    (when (and (vectorp fields) (>= (length fields) 28))
      (aset fields 26 (1+ (if (integerp (aref fields 26))
                              (aref fields 26) 0)))
      (let* ((reasons (aref fields 27))
             (entry (and (listp reasons) (assq reason reasons))))
        (if entry
            (setcdr entry (1+ (cdr entry)))
          (aset fields 27 (cons (cons reason 1)
                                (if (listp reasons) reasons nil))))))))

(defun nelisp-gui-pango--cached-matrix-fingerprint (renderer window-id)
  "Return RENDERER's saved matrix fingerprint for WINDOW-ID."
  (cdr (assq window-id
             (cdr (assq renderer nelisp-gui-pango--matrix-fingerprints)))))

(defun nelisp-gui-pango--cursor-number-label-context
    (renderer window-id buffer mode point-line reuse-p)
  "Return the line-number label context for BUFFER and POINT-LINE.
When REUSE-P is non-nil, reuse the per-window settings from the last paint;
the cursor-only guard proves those settings and row inputs are unchanged."
  (let* ((cache (and reuse-p (vectorp renderer) (> (length renderer) 15)
                     (cdr (assq window-id (aref renderer 15)))))
         (context
          (if (and (vectorp cache) (>= (length cache) 8)
                   (eq (aref cache 0) buffer) (eq (aref cache 1) mode))
              (let ((copy (copy-sequence cache)))
                (aset copy 2 point-line)
                copy)
            (vector buffer mode point-line
                    (or (emacs-redisplay--ml-local
                         'display-line-numbers-offset buffer 0) 0)
                    (emacs-redisplay--line-number-widen-p buffer)
                    (not (null (emacs-redisplay--ml-local
                                'display-line-numbers-current-absolute buffer t)))
                    (emacs-redisplay--ml-local
                     'display-line-numbers-major-tick buffer 0)
                    (emacs-redisplay--ml-local
                     'display-line-numbers-minor-tick buffer 0)))))
    (when (and (vectorp renderer) (> (length renderer) 15))
      (let ((entry (assq window-id (aref renderer 15))))
        (if entry
            (setcdr entry context)
          (aset renderer 15 (cons (cons window-id context) (aref renderer 15))))))
    context))

(defun nelisp-gui-pango--fingerprint-snapshot (fingerprint)
  "Copy mutable list fields in matrix FINGERPRINT before retaining it.
Field 51 holds live buffer-state values such as `mode-line-position'; its
list is fresh on each snapshot, so copying only the spine keeps the values
`eq' across frames and lets `equal' stop early instead of walking keymaps."
  (when (vectorp fingerprint)
    (let ((copy (copy-sequence fingerprint)))
      (dotimes (index (length copy))
        (when (consp (aref copy index))
          (aset copy index (if (= index 51)
                               (copy-sequence (aref copy index))
                             (copy-tree (aref copy index))))))
      copy)))

(defun nelisp-gui-pango--edit-snapshot (buffer)
  "Return cheap buffer edit state for BUFFER, or nil when it is dead."
  (and (buffer-live-p buffer)
       (with-current-buffer buffer
         (list buffer (buffer-size) (point)))))

(defun nelisp-gui-pango--save-matrix-fingerprints (renderer fingerprints)
  "Store FINGERPRINTS for RENDERER, replacing its prior window list."
  (let* ((entry (assq renderer nelisp-gui-pango--matrix-fingerprints))
         (previous (cdr entry))
         (saved
          (mapcar (lambda (item)
                    (let ((old (assq (car item) previous)))
                      (cons (car item)
                            (if (and old (eq (cdr item) (cdr old)))
                                (cdr old)
                              (nelisp-gui-pango--fingerprint-snapshot
                               (cdr item))))))
                  fingerprints)))
    (if entry
        (setcdr entry saved)
      (push (cons renderer saved)
            nelisp-gui-pango--matrix-fingerprints))))

(defun nelisp-gui-pango--drop-matrix-fingerprints (renderer)
  "Forget all matrix fingerprints owned by RENDERER."
  (let ((entry (assq renderer nelisp-gui-pango--matrix-fingerprints)))
    (when entry
      (setq nelisp-gui-pango--matrix-fingerprints
            (delq entry nelisp-gui-pango--matrix-fingerprints)))))

(defun nelisp-gui-pango--trace-add-ms (slot started)
  "Accumulate elapsed milliseconds in paint trace slot SLOT."
  (when (and started (vectorp nelisp-gui-pango--trace-fields))
    (aset nelisp-gui-pango--trace-fields slot
          (+ (aref nelisp-gui-pango--trace-fields slot)
             (* 1000.0 (- (float-time) started))))))

(defun nelisp-gui-pango--trace-add-count (slot &optional amount)
  "Add numeric AMOUNT to paint trace counter SLOT when tracing."
  (when (and (vectorp nelisp-gui-pango--trace-fields)
             (< slot (length nelisp-gui-pango--trace-fields)))
    (aset nelisp-gui-pango--trace-fields slot
          (+ (aref nelisp-gui-pango--trace-fields slot) (or amount 1)))))

(defun nelisp-gui-pango--trace-cursor-number-ms (started previous)
  "Record the inclusive cursor-number paint duration from STARTED.
PREVIOUS is slot 25 before this path; nested number painters are included once."
  (when (and started (vectorp nelisp-gui-pango--trace-fields)
             (> (length nelisp-gui-pango--trace-fields) 25))
    (aset nelisp-gui-pango--trace-fields 25
          (+ (or previous 0.0) (* 1000.0 (- (float-time) started))))))
(defvar nelisp-gui-pango-maximum-layouts 256
  "Maximum retained native run layouts for one renderer.
Run origins can disappear as faces, regions and popup contents change.
Clear the owned cache on capacity pressure; plain typing reuses its layouts.")
(defconst nelisp-gui-pango--metric-sample
  "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789")

(defun nelisp-gui-pango--text (layout text &optional renderer)
  "Set LAYOUT's copied UTF-8 text, reusing RENDERER's owned scratch mapping."
  (let* ((bytes (encode-coding-string text 'utf-8)) (n (length bytes))
         (cache (and renderer (aref renderer 12)))
         (owner (and cache (aref cache 0))))
    (if (not renderer)
        ;; Configuration precedes renderer creation; retain transient ownership.
        (let ((o (nl-ffi-memory-cstring bytes)))
          (unwind-protect
              (nelisp-gui-xcb-fast-call "pango_layout_set_text" [:void :pointer :pointer :sint32]
                                   layout (nl-ffi-memory-address o) n)
            (nl-ffi-memory-release o)))
      (when (or (null owner) (< (aref cache 1) (1+ n)))
        (let* ((capacity (max 256 (1+ n) (if cache (* 2 (aref cache 1)) 0)))
               (new (nl-ffi-memory-allocate capacity)) (complete nil))
          (unwind-protect
              (progn
                (when owner (nl-ffi-memory-release owner))
                (setq owner new)
                (aset renderer 12 (vector owner capacity))
                (setq complete t))
            (unless complete (nl-ffi-memory-release new)))))
      (let ((p (nl-ffi-memory-address owner)))
        ;; The runtime primitive copies the encoded string's bytes in one call.
        (unless (= (ptr-write-bytes p bytes) n)
          (error "Pango: short UTF-8 copy"))
        (ptr-write-u8 p n 0)
        (nelisp-gui-xcb-fast-call "pango_layout_set_text" [:void :pointer :pointer :sint32] layout p n)))))

(defun nelisp-gui-pango--font-family-runs-untraced (text &optional font-family rules rules-known-p)
  "Return TEXT's configured font families as UTF-8 byte ranges."
  (if font-family
      (list (vector font-family 0 (length (encode-coding-string text 'utf-8))))
    (let* ((active-rules (if rules-known-p rules
                           (nelisp-gui-pango--cached-frame-fontset-rules
                            (or nelisp-gui-pango--painting-frame
                                (selected-frame)))))
           (key (and active-rules (list text active-rules)))
           (cached (and key (gethash key nelisp-gui-pango--font-family-run-cache :missing))))
      (if (not (eq cached :missing))
          (copy-tree cached)
        (let ((runs
               (when active-rules
                 (let ((i 0) (byte 0) result)
                   (while (< i (length text))
                     (let* ((character (aref text i))
                            (family (emacs-cc-fontset-1--family-for-char-in-rules
                                     character active-rules))
                            (end (+ byte (length (encode-coding-string
                                                  (char-to-string character) 'utf-8)))))
                       (when family
                         (let ((last (car result)))
                           (if (and last (equal (aref last 0) family)
                                    (= (aref last 2) byte))
                               (aset last 2 end)
                             (push (vector family byte end) result))))
                       (setq byte end i (1+ i))))
                   (nreverse result)))))
          (when key
            (when (>= (hash-table-count nelisp-gui-pango--font-family-run-cache) 256)
              (clrhash nelisp-gui-pango--font-family-run-cache))
            (puthash key (copy-tree runs) nelisp-gui-pango--font-family-run-cache))
          runs)))))


(defun nelisp-gui-pango--font-family-runs (text &optional font-family rules rules-known-p)
  "Return configured font families and time fontset fallback work."
  (let ((started (and nelisp-gui-pango--trace-fields (float-time))))
    (unwind-protect
        (nelisp-gui-pango--font-family-runs-untraced
         text font-family rules rules-known-p)
      (nelisp-gui-pango--trace-add-ms 23 started))))
(defun nelisp-gui-pango--set-font-family-runs (layout runs)
  "Install owned Pango font-family attributes for LAYOUT from RUNS."
  (let ((attrs (and runs
                    (nelisp-gui-xcb-fast-call "pango_attr_list_new" [:pointer]))))
    (unwind-protect
        (progn
          (dolist (run runs)
            (let* ((family (aref run 0))
                   (owner (nl-ffi-memory-cstring family))
                   (attr nil) (inserted nil))
              (unwind-protect
                  (progn
                    (setq attr
                          (nelisp-gui-xcb-call
                           "pango_attr_family_new" [:pointer :pointer]
                           (nl-ffi-memory-address owner)))
                    ;; PangoAttribute begins with a class pointer followed by
                    ;; guint start_index/end_index fields (C ABI alignment).
                    (let ((offset (if (> most-positive-fixnum 4294967295) 8 4)))
                      (ptr-write-u32 attr offset (aref run 1))
                      (ptr-write-u32 attr (+ offset 4) (aref run 2)))
                    (nelisp-gui-xcb-call "pango_attr_list_insert"
                                         [:void :pointer :pointer] attrs attr)
                    (setq inserted t))
                (nl-ffi-memory-release owner)
                (when (and attr (not inserted))
                  (nelisp-gui-xcb-fast-call "pango_attribute_destroy"
                                       [:void :pointer] attr)))))
          ;; The layout retains the attribute list; unref our local owner.
          (nelisp-gui-xcb-call "pango_layout_set_attributes"
                               [:void :pointer :pointer] layout (or attrs 0)))
      (when attrs
        (nelisp-gui-xcb-fast-call "pango_attr_list_unref" [:void :pointer] attrs)))))

(defun nelisp-gui-pango-fontset-changed (frame)
  "Request a repaint after FRAME's fontset changes."
  ;; The setter can report a public frame object while painting looks up the
  ;; distinct internal frame object.  Clear both cached identities together.
  (clrhash nelisp-gui-pango--frame-fontset-rules-cache)
  (clrhash nelisp-gui-pango--cjk-font-candidate-cache)
  (when (boundp 'emacs-cc-font-1--cache-generation)
    (setq emacs-cc-font-1--cache-generation
          (1+ emacs-cc-font-1--cache-generation)))
  ;; Fontset rules affect glyph selection even when face attributes do not
  ;; change.  Advance the redisplay face generation so cached row fingerprints
  ;; and source/token keys cannot retain glyphs resolved with the old rules.
  (when (fboundp 'emacs-redisplay-face-cache-clear)
    (emacs-redisplay-face-cache-clear))
  (when (boundp 'emacs-redisplay--pixel-font-cache)
    (clrhash emacs-redisplay--pixel-font-cache))
  (when (and (or (not (fboundp 'selected-frame))
                 (eq frame (selected-frame)))
             (boundp 'nelisp-gui-pango-force-paint))
    (setq nelisp-gui-pango-force-paint t)
    (when (boundp 'nelisp-gui-frontend--paint-needed)
      (setq nelisp-gui-frontend--paint-needed t))))

(defun nelisp-gui-pango--size-untraced (layout &optional renderer)
  "Read LAYOUT size into reusable renderer storage, or a transient owner."
  (let ((o (or (and renderer (aref renderer 13)) (nl-ffi-memory-allocate 8))))
    (when renderer (aset renderer 13 o))
    (unwind-protect
        (let ((p (nl-ffi-memory-address o)))
          (nelisp-gui-xcb-fast-call "pango_layout_get_pixel_size" [:void :pointer :pointer :pointer]
                               layout p (+ p 4))
          (cons (nl-ffi-libffi-u32 p 0) (nl-ffi-libffi-u32 p 4)))
      (unless renderer (nl-ffi-memory-release o)))))


(defun nelisp-gui-pango--size (layout &optional renderer)
  "Read LAYOUT size and record the shaping/query time while tracing."
  (let ((started (and nelisp-gui-pango--trace-fields (float-time))))
    (unwind-protect
        (nelisp-gui-pango--size-untraced layout renderer)
      (nelisp-gui-pango--trace-add-ms 24 started))))
(defun nelisp-gui-pango--cell-metrics (layout &optional renderer)
  "Return average ASCII cell width and line height for LAYOUT."
  (nelisp-gui-pango--text layout nelisp-gui-pango--metric-sample renderer)
  (let ((size (nelisp-gui-pango--size layout renderer)))
    (cons (max 1 (round (/ (float (car size))
                           (length nelisp-gui-pango--metric-sample))))
          (max 1 (cdr size)))))

(defun nelisp-gui-pango-font-family-list ()
  "Return installed font family names from Pango's default Cairo font map.
This uses no display connection.  The map and its families are borrowed;
only the returned family pointer array and the local output storage are owned."
  (ffi:library "libpangocairo-1.0.so.0")
  (ffi:library "libglib-2.0.so.0")
  (let* ((map (nelisp-gui-xcb-call "pango_cairo_font_map_get_default" [:pointer]))
         (out (nl-ffi-memory-allocate 16))
         (p (nl-ffi-memory-address out))
         (families 0)
         (count 0)
         (result nil))
    (unwind-protect
        (progn
          (ptr-write-u64 p 0 0)
          (ptr-write-u32 p 8 0)
          (when (> map 0)
            (nelisp-gui-xcb-call "pango_font_map_list_families"
                                 [:void :pointer :pointer :pointer] map p (+ p 8))
            (setq families (ptr-read-u64 p 0)
                  count (nl-ffi-libffi-u32 p 8))
            (let ((i 0))
              (while (< i count)
                (let* ((family (ptr-read-u64 families (* i 8)))
                       (name (and (> family 0)
                                  (nelisp-gui-xcb-call "pango_font_family_get_name"
                                                       [:pointer :pointer] family))))
                  (when (and name (> name 0))
                    (push (nl-ffi-get-string name) result)))
                (setq i (1+ i))))
          (nreverse result)))
      (when (> families 0)
        (nelisp-gui-xcb-call "g_free" [:void :pointer] families))
      (nl-ffi-memory-release out))))

(defun nelisp-gui-pango-color-values (name)
  "Return NAME's Pango RGB values, or nil when Pango does not know NAME."
  (unless (stringp name)
    (signal 'wrong-type-argument (list 'stringp name)))
  (unless (string-match-p "\0" name)
    (ffi:library "libpangocairo-1.0.so.0")
    (let ((name-owner (nl-ffi-memory-cstring (encode-coding-string name 'utf-8))))
      (unwind-protect
          (let ((color-owner (nl-ffi-memory-allocate 8)))
            (unwind-protect
                (let* ((name-address (nl-ffi-memory-address name-owner))
                       (color-address (nl-ffi-memory-address color-owner))
                       (parsed (nelisp-gui-xcb-call "pango_color_parse"
                                                    [:sint32 :pointer :pointer]
                                                    color-address name-address)))
                  (when (> parsed 0)
                    (list (nl-ffi-libffi-u16 color-address 0)
                          (nl-ffi-libffi-u16 color-address 2)
                          (nl-ffi-libffi-u16 color-address 4))))
              (nl-ffi-memory-release color-owner)))
        (nl-ffi-memory-release name-owner)))))

(defconst nelisp-gui-pango--default-font "monospace")
(defconst nelisp-gui-pango--default-font-size (* 113.0 (/ 4.0 30.0)))
(defconst nelisp-gui-pango--system-font-schema "org.gnome.desktop.interface")
(defconst nelisp-gui-pango--system-font-key "monospace-font-name")
(defconst nelisp-gui-pango--default-foreground '(0 0 0))
(defconst nelisp-gui-pango--default-background '(255 255 255))
(defconst nelisp-gui-pango--default-cursor-color '(0 0 0))

(defun nelisp-gui-pango--frame-parameter (parameter)
  "Return PARAMETER from the selected frame or its startup alists."
  (let ((value (and (fboundp 'frame-parameter)
                    (condition-case nil
                        (frame-parameter (selected-frame) parameter)
                      (error nil)))))
    (or (unless (equal value "default") value)
        (and (boundp 'initial-frame-alist)
             (cdr (assq parameter initial-frame-alist)))
        (and (boundp 'default-frame-alist)
             (cdr (assq parameter default-frame-alist))))))

(defun nelisp-gui-pango--font-parameter (font)
  "Return (FAMILY SIZE UNIT) parsed from FONT when possible.
UNIT is `pixel' for XLFD pixel size and `point' for a human-readable
font name, whose trailing size follows GNU's point-size convention."
  (when (stringp font)
    (if (and (> (length font) 0) (= (aref font 0) ?-))
        (let ((fields (split-string (substring font 1) "-" nil)))
          (when (>= (length fields) 7)
            (list (nth 1 fields)
                  (and (string-match-p "\\`[0-9]+\\'" (nth 6 fields))
                       (string-to-number (nth 6 fields)))
                  'pixel)))
      (cond
       ((string-match "\\`\\(.*[^ ]\\) +\\([0-9]+\\(?:\\.[0-9]+\\)?\\)\\'" font)
        (list (match-string 1 font) (string-to-number (match-string 2 font)) 'point))
       ((string-match "\\`\\(.+\\)-\\([0-9]+\\(?:\\.[0-9]+\\)?\\)\\'" font)
        (list (match-string 1 font) (string-to-number (match-string 2 font)) 'point))
       (t (list font nil nil))))))

(defun nelisp-gui-pango--weight-value (weight)
  "Translate Emacs WEIGHT to the corresponding Pango weight number."
  (or (cdr (assq weight
                 '((ultra-light . 200) (extra-light . 200) (light . 300)
                   (semi-light . 350) (book . 380) (normal . 400)
                   (regular . 400) (medium . 500) (semi-bold . 600) (demi-bold . 600)
                   (bold . 700) (extra-bold . 800) (ultra-bold . 800)
                   (heavy . 900) (black . 900))))
      400))

(defun nelisp-gui-pango--style-value (slant)
  "Translate Emacs SLANT to Pango's normal, oblique, or italic value."
  (cond ((eq slant 'italic) 2) ((eq slant 'oblique) 1) (t 0)))

(defun nelisp-gui-pango--usable-face-value (attribute)
  "Return the effective default-face ATTRIBUTE, ignoring unspecified values."
  (let ((value (and (fboundp 'face-attribute)
                    (condition-case nil
                        (face-attribute 'default attribute nil t)
                      (error nil)))))
    (unless (memq value '(nil unspecified)) value)))

(defun nelisp-gui-pango--font-settings (&optional font frame)
  "Return (FAMILY PIXEL-SIZE WEIGHT STYLE) for FONT or FRAME's default face."
  (let* ((frame-font (nelisp-gui-pango--frame-parameter 'font))
         (frame-font (unless (and nelisp-gui-pango--published-font-name
                                  (equal frame-font
                                         nelisp-gui-pango--published-font-name))
                       frame-font))
         (parsed (nelisp-gui-pango--font-parameter (or font frame-font)))
         (parsed-family (car parsed))
         (parsed (unless (equal (downcase (or parsed-family "")) "default") parsed))
         (family (or (car parsed)
                     (nelisp-gui-pango--usable-face-value :family)))
         (family (unless (equal (downcase (or family "")) "default") family))
         (height (nelisp-gui-pango--usable-face-value :height))
         (height (and (numberp height) (> height 1) height))
         (weight (nelisp-gui-pango--weight-value
                  (nelisp-gui-pango--usable-face-value :weight)))
         (style (nelisp-gui-pango--style-value
                 (nelisp-gui-pango--usable-face-value :slant)))
         (generic-default
          (and (equal (downcase (or family "")) "monospace")
               (or (null height) (and (numberp height) (<= height 100)))
               (= weight 400) (= style 0)))
         (system-font
          (and (null parsed) generic-default
               (nelisp-gui-pango--font-parameter
                (nelisp-gui-pango--system-monospace-font))))
         (size (cond ((and (nth 1 parsed)
                           (eq (nth 2 parsed) 'point))
                      (* (nth 1 parsed) (/ 4.0 3.0)))
                     ((and (nth 1 parsed) (eq (nth 2 parsed) 'pixel))
                      (float (nth 1 parsed)))
                     (system-font
                      (if (eq (nth 2 system-font) 'point)
                          (* (nth 1 system-font) (/ 4.0 3.0))
                        (float (nth 1 system-font))))
                     ((numberp height) (* height (/ 4.0 30.0)))
                     (t nelisp-gui-pango-font-size)))
         (family (or (and system-font (car system-font)) family
                     nelisp-gui-pango-font)))
    (ignore frame)
    (list family size weight style)))

(defun nelisp-gui-pango--fontconfig-family (family &optional character)
  "Return Fontconfig's realized family for FAMILY and CHARACTER."
  (when (and (stringp family) (> (length family) 0))
    (let* ((character (or character ?M))
           (key (list (copy-sequence family) character))
           (cached (gethash key nelisp-gui-pango--fontconfig-family-cache :missing)))
      (if (not (eq cached :missing))
          (and cached (copy-sequence cached))
        (let ((resolved
               (or (and (require 'emacs-font-ffi nil t)
                        (fboundp 'emacs-font-ffi-fontconfig-match)
                        (condition-case nil
                            (plist-get (emacs-font-ffi-fontconfig-match
                                        family nil character) :family)
                          (error nil)))
                   (let* ((families (nelisp-gui-pango-font-family-list))
                          (downcase-family (downcase family)))
                     (catch 'found
                       (dolist (candidate families)
                         (when (equal (downcase candidate) downcase-family)
                           (throw 'found candidate))))))))
          ;; Fontconfig matching is stable for a family/character pair during
          ;; one GUI session and otherwise pays a native lookup on each
          ;; mode-line evaluation. Keep the cache bounded and return copies.
          (when (>= (hash-table-count nelisp-gui-pango--fontconfig-family-cache) 128)
            (clrhash nelisp-gui-pango--fontconfig-family-cache))
          (puthash key (and resolved (copy-sequence resolved))
                   nelisp-gui-pango--fontconfig-family-cache)
          resolved)))))

(defun nelisp-gui-pango--fontconfig-pattern-integer (pattern property)
  "Return integer PROPERTY from Fontconfig PATTERN, or nil."
  (let ((key (emacs-font-ffi--cstring property))
        (out (nl-ffi-memory-allocate 4)))
    (unwind-protect
        (and (= 0 (emacs-font-ffi--fc-call
                   "FcPatternGetInteger" :sint32
                   '(:pointer :pointer :sint32 :pointer) pattern
                   (emacs-font-ffi--address key) 0
                   (nl-ffi-memory-address out)))
             (nl-ffi-libffi-u32 (nl-ffi-memory-address out) 0))
      (nl-ffi-memory-release key)
      (nl-ffi-memory-release out))))

(defun nelisp-gui-pango--cjk-script (character)
  "Return the script cache class for CJK CHARACTER."
  (let ((script (and (boundp 'char-script-table)
                     (char-table-range char-script-table character))))
    (cond ((and (eq script 'han) (>= character #x20000)) 'han-sip)
          ((eq script 'han) 'han)
          ((and (eq script 'kana) (<= #xff61 character #xff9f)) 'kana-halfwidth)
          ((and (eq script 'kana) (= character #x30a0)) 'kana-extended)
          ((eq script 'kana) 'kana)
          ((eq script 'hangul) 'hangul)
          ((eq script 'bopomofo) 'bopomofo)
          ((eq script 'cjk-misc) 'cjk-misc)
          ((and (<= #xff61 character) (<= character #xff9f)) 'kana-halfwidth)
          ((and (<= #x20000 character) (<= character #x323af)) 'han-sip)
          ((and (<= #x3040 character) (<= character #x30ff)) 'kana)
          ((and (<= #x3000 character) (<= character #x303f)) 'cjk-misc)
          ((and (<= #xff01 character) (<= character #xffef)) 'cjk-misc)
          ((and (<= #x2e80 character) (<= character #x9fff)) 'han)
          ((and (<= #xf900 character) (<= character #xfaff)) 'han)
          ((and (<= #xac00 character) (<= character #xd7af)) 'hangul)
          ((or (and (<= #x3100 character) (<= character #x312f))
               (and (<= #x31a0 character) (<= character #x31bf))) 'bopomofo))))

(defun nelisp-gui-pango--cjk-registry-representative (script _character)
  "Return GNU's representative character for the fallback registry SCRIPT."
  (pcase script
    ('han #x4e13)
    ('kana #x4e55)
    ('kana-extended #x30a0)
    ('kana-halfwidth #xff71)
    ('hangul #xac00)
    ('bopomofo #x3105)
    ('han-sip #x20000)
    ('cjk-misc #x4e13)))

(defun nelisp-gui-pango--fontconfig-cjk-object-set ()
  "Return the process-wide FcObjectSet for GNU's CJK projection."
  (when (and (require 'emacs-font-ffi nil t)
             (emacs-font-ffi-available-p))
    (unless nelisp-gui-pango--fontconfig-cjk-initialized
      (setq nelisp-gui-pango--fontconfig-cjk-initialized
            (= 1 (emacs-font-ffi--fc-call "FcInit" :sint32 nil))))
    (when nelisp-gui-pango--fontconfig-cjk-initialized
      (or nelisp-gui-pango--fontconfig-cjk-object-set
          (let ((objects (emacs-font-ffi--fc-call "FcObjectSetCreate" :pointer nil))
                (names '("foundry" "family" "weight" "slant" "width" "pixelsize"
                         "spacing" "scalable" "style" "file" "index" "capability"
                         "fontformat" "color" "variable"))
                (ok t))
            (when (and (integerp objects) (> objects 0))
              (while (and names ok)
                (let ((owner (emacs-font-ffi--cstring (car names))))
                  (unwind-protect
                      (setq ok
                            (condition-case nil
                                (= 1 (emacs-font-ffi--fc-call
                                      "FcObjectSetAdd" :sint32
                                      '(:pointer :pointer) objects
                                      (emacs-font-ffi--address owner)))
                              (error nil)))
                    (nl-ffi-memory-release owner)))
                (setq names (cdr names)))
              (if ok
                  (progn
                    (setq nelisp-gui-pango--fontconfig-cjk-object-set objects)
                    (add-hook 'kill-emacs-hook
                              #'nelisp-gui-pango--release-cjk-font-resources))
                (emacs-font-ffi--fc-call "FcObjectSetDestroy" :void
                                          '(:pointer) objects)))
            nelisp-gui-pango--fontconfig-cjk-object-set)))))

(defun nelisp-gui-pango--release-cjk-font-resources ()
  "Release process-cached FreeType faces and the shared Fontconfig object set."
  (when (fboundp 'emacs-font-ffi--fc-call)
    (maphash (lambda (_key state)
               (when (and (vectorp state) (> (length state) 0)
                          (integerp (aref state 0)) (> (aref state 0) 0))
                 (emacs-font-ffi--fc-call "FcFontSetDestroy" :void '(:pointer)
                                          (aref state 0))))
             nelisp-gui-pango--cjk-fontconfig-enumeration-cache))
  (clrhash nelisp-gui-pango--cjk-fontconfig-enumeration-cache)
  (when (fboundp 'emacs-font-ffi-release)
    (maphash (lambda (_key entry)
               (when (consp entry)
                 (emacs-font-ffi-release (car entry))))
             nelisp-gui-pango--cjk-native-font-cache))
  (clrhash nelisp-gui-pango--cjk-native-font-cache)
  (clrhash nelisp-gui-pango--cjk-glyph-advance-cache)
  (when (and nelisp-gui-pango--fontconfig-cjk-object-set
             (fboundp 'emacs-font-ffi--fc-call))
    (emacs-font-ffi--fc-call "FcObjectSetDestroy" :void '(:pointer)
                              nelisp-gui-pango--fontconfig-cjk-object-set)
    (setq nelisp-gui-pango--fontconfig-cjk-object-set nil)))

(defun nelisp-gui-pango--fontconfig-cjk-enumeration-state (character script)
  "Return the process-owned lazy GNU-order FcFontSet state for SCRIPT."
  (let* ((key (list nelisp-gui-pango-font script))
         (cached (gethash key nelisp-gui-pango--cjk-fontconfig-enumeration-cache
                          :missing)))
    (if (not (eq cached :missing))
        (unless (eq cached :unavailable) cached)
      (let* ((objects (nelisp-gui-pango--fontconfig-cjk-object-set))
             (pattern-text (and objects
                                (emacs-font-ffi--cstring
                                 (format ":charset=%x:lang=%s"
                                         (nelisp-gui-pango--cjk-registry-representative
                                          script character)
                                         (pcase script
                                           ('kana "ja") ('kana-extended "ja")
                                           ('kana-halfwidth "ja") ('hangul "ko")
                                           ('bopomofo "zh-tw") (_ "zh-cn"))))))
             (pattern (and pattern-text
                           (emacs-font-ffi--fc-call
                            "FcNameParse" :pointer '(:pointer)
                            (emacs-font-ffi--address pattern-text))))
             (fontset 0) (state nil))
        (unwind-protect
            (when (and objects (integerp pattern) (> pattern 0))
              (setq fontset
                    (emacs-font-ffi--fc-call
                     "FcFontList" :pointer '(:pointer :pointer :pointer)
                     0 pattern objects))
              (when (and (integerp fontset) (> fontset 0))
                (setq state
                      (vector fontset (ptr-read-u64 fontset 8)
                              (min 512 (nl-ffi-libffi-u32 fontset 0))
                              0 nil nil (make-hash-table :test #'equal)))
                ;; Ownership moves into the process cache and is released by
                ;; `nelisp-gui-pango--release-cjk-font-resources'.
                (setq fontset 0)))
          (when (and (integerp fontset) (> fontset 0))
            (emacs-font-ffi--fc-call "FcFontSetDestroy" :void '(:pointer)
                                      fontset))
          (when (and (integerp pattern) (> pattern 0))
            (emacs-font-ffi--fc-call "FcPatternDestroy" :void '(:pointer)
                                      pattern))
          (when pattern-text (nl-ffi-memory-release pattern-text)))
        (puthash key (or state :unavailable)
                 nelisp-gui-pango--cjk-fontconfig-enumeration-cache)
        state))))

(defun nelisp-gui-pango--fontconfig-cjk-next-candidate (state)
  "Decode and append the next eligible candidate from FcFontSet STATE."
  (let ((count (aref state 2)) (next (aref state 3)) (result nil))
    (while (and (< next count) (not result))
      (let* ((item (ptr-read-u64 (aref state 1) (* next 8)))
             (weight (and (> item 0)
                          (nelisp-gui-pango--fontconfig-pattern-integer
                           item "weight")))
             (slant (and (> item 0)
                         (nelisp-gui-pango--fontconfig-pattern-integer
                          item "slant")))
             (width (and (> item 0)
                         (nelisp-gui-pango--fontconfig-pattern-integer
                          item "width"))))
        (aset state 3 (1+ next))
        (setq next (1+ next))
        (when (and (= (or weight -1) 80)
                   (= (or slant -1) 0)
                   (= (or width -1) 100))
          (let* ((family (emacs-font-ffi--pattern-string item "family"))
                 (file (emacs-font-ffi--pattern-string item "file"))
                 (index (nelisp-gui-pango--fontconfig-pattern-integer
                         item "index"))
                 (identity (and file (cons file index))))
            (when (and family identity (not (gethash identity (aref state 6))))
              (puthash identity t (aref state 6))
              (let ((cell (list (list :family family :file file :index index
                                      :weight weight :slant slant :width width))))
                (if (aref state 5)
                    (setcdr (aref state 5) cell)
                  (aset state 4 cell))
                (aset state 5 cell)
                (setq result cell)))))))
    result))

(defun nelisp-gui-pango--fontconfig-cjk-find-covering (state character)
  "Return the first GNU-ordered candidate in STATE that covers CHARACTER."
  (let ((next (aref state 4)))
    (catch 'covered
      (while t
        (while next
          (let ((candidate (car next)))
            (when (nelisp-gui-pango--fontconfig-candidate-advance
                   candidate character)
              (throw 'covered candidate)))
          (setq next (cdr next)))
        (setq next (nelisp-gui-pango--fontconfig-cjk-next-candidate state))
        (unless next (throw 'covered nil))))))

(defun nelisp-gui-pango--fontconfig-explicit-candidate
    (family character script)
  "Return FAMILY's cached Fontconfig match for CHARACTER and SCRIPT."
  (let* ((key (list nelisp-gui-pango-font nelisp-gui-pango-font-size
                    script family character))
         (cached (gethash key nelisp-gui-pango--cjk-explicit-candidate-cache
                          :missing)))
    (if (not (eq cached :missing)) cached
      (let ((candidate nil))
        (when (and (stringp family) (> (length family) 0)
                   (require 'emacs-font-ffi nil t)
                   (emacs-font-ffi-available-p))
          (let ((match (emacs-font-ffi-fontconfig-match family nil character)))
            (when (and match (equal family (plist-get match :family)))
              (setq candidate
                    (list :family family :file (plist-get match :file)
                          :index (plist-get match :index) :explicit t)))))
        (puthash key candidate nelisp-gui-pango--cjk-explicit-candidate-cache)
        candidate))))

(defun nelisp-gui-pango--fontconfig-cjk-candidates
    (character script &optional coverage-rescan)
  "Return explicit then GNU-order fallback candidates covering CHARACTER.
The ordered FcFontList projection is cached independently of frame rules."
  (let* ((rules (unless coverage-rescan
                  (nelisp-gui-pango--cached-frame-fontset-rules
                   (or nelisp-gui-pango--painting-frame (selected-frame)))))
         (explicit (and rules
                        (emacs-cc-fontset-1--family-for-char-in-rules
                         character rules)))
         (rule-identity (and rules (copy-tree rules)))
         (generation (and (boundp 'emacs-cc-font-1--cache-generation)
                          emacs-cc-font-1--cache-generation))
         (key (if coverage-rescan
                  (list nelisp-gui-pango-font nelisp-gui-pango-font-size
                        script :coverage character)
                (list nelisp-gui-pango-font nelisp-gui-pango-font-size script
                      generation rule-identity explicit character)))
         (cached (gethash key nelisp-gui-pango--cjk-font-candidate-cache
                          :missing)))
    (if (not (eq cached :missing))
        cached
      (let* ((explicit-candidate
              (and (not coverage-rescan) explicit
                   (nelisp-gui-pango--fontconfig-explicit-candidate
                    explicit character script)))
             (explicit-covers
              (and explicit-candidate
                   (nelisp-gui-pango--fontconfig-candidate-advance
                    explicit-candidate character)))
             (winner
              (unless explicit-covers
                (let ((state (nelisp-gui-pango--fontconfig-cjk-enumeration-state
                              character script)))
                  (and (vectorp state)
                       (nelisp-gui-pango--fontconfig-cjk-find-covering
                        state character)))))
             (result (append (and explicit-candidate (list explicit-candidate))
                             (if winner (list winner)
                               (unless explicit-covers
                                 (list nelisp-gui-pango-font))))))
        (unless result (setq result (list nelisp-gui-pango-font)))
        (when (>= (hash-table-count nelisp-gui-pango--cjk-font-candidate-cache)
                  128)
          (clrhash nelisp-gui-pango--cjk-font-candidate-cache))
        (puthash key result nelisp-gui-pango--cjk-font-candidate-cache)
        result))))

(defun nelisp-gui-pango--fontconfig-candidate-advance (candidate character)
  "Return CANDIDATE's (ADVANCE . FAMILY) for CHARACTER, if covered."
  (when (and (listp candidate) (plist-get candidate :file)
             (fboundp 'emacs-font-ffi-acquire)
             (fboundp 'emacs-font-ffi-char-metrics))
    (let* ((size (max 1 (floor nelisp-gui-pango-font-size))) ; as `--font-width'
           (file (plist-get candidate :file))
           (index (or (plist-get candidate :index) 0))
           (metric-key (list file index size character))
           (cached (gethash metric-key
                            nelisp-gui-pango--cjk-glyph-advance-cache
                            :missing)))
      (if (not (eq cached :missing))
          (and (numberp cached) (> cached 0)
               (cons cached (plist-get candidate :family)))
        (let* ((native-key (list file index size))
               (entry (gethash native-key
                               nelisp-gui-pango--cjk-native-font-cache))
               (acquired (or entry (emacs-font-ffi-acquire file size index))))
          (when (and acquired (not entry))
            (puthash native-key acquired
                     nelisp-gui-pango--cjk-native-font-cache))
          (let* ((native (cdr-safe acquired))
                 (advance (and native
                               (plist-get
                                (emacs-font-ffi-char-metrics native character)
                                :advance))))
            (when native
              (puthash metric-key
                       (if (and (numberp advance) (> advance 0))
                           advance :no-glyph)
                       nelisp-gui-pango--cjk-glyph-advance-cache))
            (and (numberp advance) (> advance 0)
                 (cons advance (plist-get candidate :family)))))))))

(defun nelisp-gui-pango--font-object-for-family-char (family character)
  "Return a realized font object for CHARACTER using FAMILY as its base."
  (when (and (stringp family) (> (length family) 0)
             (integerp character) (fboundp 'emacs-cc-font-1--font-object-for-char))
    (let ((nelisp-gui-pango-font family))
      (emacs-cc-font-1--font-object-for-char character))))

(defun nelisp-gui-pango--set-description-family (description family)
  "Set DESCRIPTION's family to FAMILY using an owned UTF-8 string."
  (let ((owner (nl-ffi-memory-cstring (encode-coding-string family 'utf-8))))
    (unwind-protect
        (nelisp-gui-xcb-call "pango_font_description_set_family"
                             [:void :pointer :pointer] description
                             (nl-ffi-memory-address owner))
      (nl-ffi-memory-release owner))))

(defun nelisp-gui-pango--system-monospace-font ()
  "Return GNOME's monospace preference with a two-second time bound."
  (let ((timeout-command (and (fboundp 'executable-find)
                              (executable-find "timeout")))
        (gsettings-command (and (fboundp 'executable-find)
                                (executable-find "gsettings"))))
    (when (and timeout-command gsettings-command (fboundp 'call-process))
      (condition-case nil
          (with-temp-buffer
            (let ((status (call-process timeout-command nil t nil
                                        "-k" "1s" "2s"
                                        gsettings-command "get"
                                        nelisp-gui-pango--system-font-schema
                                        nelisp-gui-pango--system-font-key)))
              (when (and (integerp status) (= status 0)
                         (> (buffer-size) 2) (<= (buffer-size) 260)
                         (string-match
                          "\\`'\\([[:alnum:]_.,+-]+\\(?:[ \t]+[[:alnum:]_.,+-]+\\)*\\)'[ \t\r\n]*\\'"
                          (buffer-string)))
                (match-string 1 (buffer-string)))))
        (error nil)))))

(defun nelisp-gui-pango--configured-color (parameter renderer-default stock-default)
  "Return frame PARAMETER unless RENDERER-DEFAULT is a custom override."
  (if (not (equal renderer-default stock-default))
      renderer-default
    (let* ((frame (and (fboundp 'emacs-frame-selected-frame)
                       (nelisp-gui-pango--current-frame)))
           (xcb-frame (and frame
                           (fboundp 'emacs-frame-p)
                           (emacs-frame-p frame)
                           (fboundp 'emacs-frame-backend)
                           (eq (emacs-frame-backend frame) 'xcb)))
           (value (if (and frame (fboundp 'emacs-frame-frame-parameter))
                      (emacs-frame-frame-parameter frame parameter)
                    (nelisp-gui-pango--frame-parameter parameter)))
           (key (list value renderer-default))
           (entry (assoc (cons frame parameter) nelisp-gui-pango--color-cache)))
      (if (and entry (equal (car (cdr entry)) key))
          (cdr (cdr entry))
        (let* ((rgb (and xcb-frame (stringp value)
                         (nelisp-gui-pango-color-values value)))
               (color (if rgb
                          (mapcar (lambda (channel) (round (/ channel 257.0))) rgb)
                        renderer-default))
               (cached (cons key color)))
          (if entry
              (setcdr entry cached)
            (push (cons (cons frame parameter) cached)
                  nelisp-gui-pango--color-cache))
          color)))))

(defun nelisp-gui-pango--publish-frame-colors ()
  "Set missing XCB color parameters to GNU's stock black/white defaults."
  (when (and (fboundp 'selected-frame) (fboundp 'set-frame-parameter))
    (let ((frame (selected-frame)))
      (dolist (entry '((foreground-color . "black")
                       (background-color . "white")
                       (cursor-color . "black")))
        (let* ((renderer-symbol
                (cdr (assq (car entry)
                           '((foreground-color . nelisp-gui-pango-foreground)
                             (background-color . nelisp-gui-pango-background)
                             (cursor-color . nelisp-gui-pango-cursor-color)))))
               (stock (cdr (assq (car entry)
                                 '((foreground-color . (0 0 0))
                                   (background-color . (255 255 255))
                                   (cursor-color . (0 0 0)))))))
          (unless (or (nelisp-gui-pango--frame-parameter (car entry))
                      (not (equal (symbol-value renderer-symbol) stock)))
            (set-frame-parameter frame (car entry) (cdr entry)))))
      (unless (nelisp-gui-pango--frame-parameter 'display-type)
        (set-frame-parameter frame 'display-type 'color)))))

(defun nelisp-gui-pango-configure (&optional dpi)
  "Realize a fresh Pango context at resource DPI before creating the window."
  (setq dpi (or (and (numberp dpi) (> dpi 0) dpi)
                (let ((environment-dpi (getenv "NELISP_GUI_DPI")))
                  (and environment-dpi
                       (> (string-to-number environment-dpi) 0)
                       (string-to-number environment-dpi)))
                (let ((frame-dpi (nelisp-gui-pango--frame-parameter 'dpi)))
                  (and (numberp frame-dpi) (> frame-dpi 0) frame-dpi))
                96))
  (nelisp-gui-pango--publish-frame-colors)
  (let ((startup-font (nelisp-gui-pango--frame-parameter 'font)))
    (when (and startup-font
               (not (equal (car (nelisp-gui-pango--font-parameter startup-font))
                           "default"))
               (equal (nelisp-gui-pango--usable-face-value :family) "default"))
      (let ((nelisp-gui-pango--font-refreshing t))
        (nelisp-gui-pango--apply-font-parameter-to-face
         startup-font (and (fboundp 'emacs-frame-selected-frame)
                           (emacs-frame-selected-frame))))))
  ;; The shared face starts at height 100 before a GUI has realized its
  ;; backend's default font.  GNU's clean -Q GUI realizes the same default at
  ;; height 113; keep an explicit startup font or family untouched.
  (when (and (equal (nelisp-gui-pango--usable-face-value :family) "default")
             (equal (nelisp-gui-pango--usable-face-value :height) 100)
             (or (null (nelisp-gui-pango--frame-parameter 'font))
                 (equal (nelisp-gui-pango--frame-parameter 'font) "default")))
    (let ((nelisp-gui-pango--font-refreshing t))
      (set-face-attribute 'default nil :height 113)))
  (let* ((settings (nelisp-gui-pango--font-settings))
         (requested-family (or (car settings) nelisp-gui-pango-font))
         (realized-family (nelisp-gui-pango--fontconfig-family requested-family))
         (custom-family (not (equal nelisp-gui-pango-font
                                    nelisp-gui-pango--default-font)))
         (custom-size (/= nelisp-gui-pango-font-size
                          nelisp-gui-pango--default-font-size)))
    (setq nelisp-gui-pango--default-monospace-p
          (equal (downcase (or requested-family ""))
                 nelisp-gui-pango--default-font))
    (unless custom-family
      (setq nelisp-gui-pango-font (or realized-family requested-family)))
    (unless custom-size
      (setq nelisp-gui-pango-font-size (or (nth 1 settings)
                                           nelisp-gui-pango--default-font-size)))
    (setq nelisp-gui-pango--realized-family
          (or realized-family nelisp-gui-pango-font)
          nelisp-gui-pango--font-weight (nth 2 settings)
          nelisp-gui-pango--font-style (nth 3 settings)))
  (dolist (lib '("libpangocairo-1.0.so.0" "libgobject-2.0.so.0")) (ffi:library lib))
  (let* ((map (nelisp-gui-xcb-call "pango_cairo_font_map_get_default" [:pointer]))
         (context (nelisp-gui-xcb-call "pango_font_map_create_context" [:pointer :pointer] map))
         (layout (nelisp-gui-xcb-call "pango_layout_new" [:pointer :pointer] context))
         (o (nl-ffi-memory-cstring nelisp-gui-pango-font))
         (desc (nelisp-gui-xcb-call "pango_font_description_from_string" [:pointer :pointer]
                                    (nl-ffi-memory-address o))))
    (unwind-protect
        (progn
          (setq nelisp-gui-pango-dpi dpi
                nelisp-gui-pango--realized-font-size
                (* nelisp-gui-pango-font-size (/ dpi 96.0)))
          (nelisp-gui-xcb-call "pango_cairo_context_set_resolution" [:void :pointer :double]
                               context (float dpi))
          (nelisp-gui-pango--set-description-family desc nelisp-gui-pango-font)
          (nelisp-gui-xcb-call "pango_font_description_set_weight"
                               [:void :pointer :sint32] desc
                               nelisp-gui-pango--font-weight)
          (nelisp-gui-xcb-call "pango_font_description_set_style"
                               [:void :pointer :sint32] desc
                               nelisp-gui-pango--font-style)
          (nelisp-gui-xcb-call "pango_font_description_set_absolute_size" [:void :pointer :double]
                               desc (* 1024.0 nelisp-gui-pango--realized-font-size))
          (nelisp-gui-xcb-call "pango_layout_set_font_description" [:void :pointer :pointer] layout desc)
          (let ((size (nelisp-gui-pango--cell-metrics layout)))
            (setq nelisp-gui-pango-cell-width
                  (max 1 (car size))
                  nelisp-gui-pango-line-height
                  (max 1 (cdr size))
                  nelisp-gui-pango-baseline
                  (/ (nelisp-gui-xcb-call "pango_layout_get_baseline" [:sint32 :pointer] layout) 1024.0))
            ;; Window widths cached under the old cell size are stale.
            (when (fboundp 'emacs-window--layout-changed)
              (emacs-window--layout-changed))))
      (nl-ffi-memory-release o)
      (nelisp-gui-xcb-call "pango_font_description_free" [:void :pointer] desc)
      (nelisp-gui-xcb-call "g_object_unref" [:void :pointer] layout)
      (nelisp-gui-xcb-call "g_object_unref" [:void :pointer] context)))
  (setq nelisp-gui-pango--configured t
        nelisp-gui-pango--color-cache nil)
  (clrhash nelisp-gui-pango--font-height-cache)
  (clrhash nelisp-gui-pango--font-width-cache)
  (clrhash nelisp-gui-pango--font-info-cache)
  (clrhash nelisp-gui-pango--fontconfig-family-cache)
  ;; Keep the public default-face attributes in step with the renderer when
  ;; startup left them at their "default" sentinels.  Explicit face values
  ;; and a font from `default-frame-alist' were already realized above.
  (let ((family (nelisp-gui-pango--usable-face-value :family))
        (height (nelisp-gui-pango--usable-face-value :height))
        (attributes nil))
    (when (equal family "default")
      (setq attributes
            (append attributes (list :family nelisp-gui-pango--realized-family))))
    (when (or (not (numberp height)) (<= height 1))
      (setq attributes
            (append attributes
                    (list :height
                          (round (* nelisp-gui-pango--realized-font-size
                                    720.0 (/ 1.0 nelisp-gui-pango-dpi)))))))
    (when attributes
      (let ((nelisp-gui-pango--font-refreshing t))
        (apply #'set-face-attribute 'default nil attributes))))
  (when (and (fboundp 'emacs-frame-selected-frame)
             (fboundp 'emacs-frame-set-frame-parameter))
    (let ((name (nelisp-gui-pango-font-name)))
      (setq nelisp-gui-pango--published-font-name name)
      (emacs-frame-set-frame-parameter (emacs-frame-selected-frame) 'font name)))
  ;; Save the normalized cheap Lisp-level values after publishing the realized
  ;; font so routine face recalculation can return before any FFI work.
  (setq nelisp-gui-pango--requested-font-settings
        (nelisp-gui-pango--font-settings)))

(defvar nelisp-gui-frontend--renderer)
(defvar nelisp-gui-frontend--timing-redisplay)
(declare-function nelisp-gui-frontend--point "nelisp-gui-frontend")

(defun nelisp-gui-pango--natural-cjk-width (text)
  "Return TEXT's matrix-equivalent width for simple CJK lines, or nil."
  (when (and (stringp text) (not (string-match-p "[\t\n]" text))
             (fboundp 'emacs-redisplay--measure-pixel-font)
             (fboundp 'emacs-redisplay--cjk-character-p))
    (let ((emacs-redisplay--pixel-cell-width nelisp-gui-pango-cell-width)
          (index 0) (pixels 0) (cjk-metric nil) (simple t))
      (while (and simple (< index (length text)))
        (let* ((char (aref text index))
               (cjk (and (>= char #x2e80)
                         (emacs-redisplay--cjk-character-p char)))
               (ascii-printable (and (<= ?\s char) (<= char ?~)))
               (ellipsis (= char #x2026))
               (metric (and (or cjk ascii-printable ellipsis)
                            (emacs-redisplay--measure-pixel-font char 'default)))
               (family (cdr-safe metric))
               (advance (car-safe metric)))
          (unless (or ascii-printable cjk ellipsis)
            (setq simple nil))
          (when (and cjk family) (setq cjk-metric t))
          (setq pixels
                (+ pixels
                   (if (or cjk ellipsis)
                       (or advance (* (max 0 (char-width char))
                                      nelisp-gui-pango-cell-width))
                     (or advance nelisp-gui-pango-cell-width)))
                index (1+ index))))
      (and simple cjk-metric pixels))))

(defun nelisp-gui-pango-natural-size (r text)
  "Measure a string with the same font, tabs and DPI as painting."
  (let* ((layout (aref r 2)) (desc (aref r 3))
         ;; Keep the trial's helper off the common ASCII-run path.
         (cjk-width (and (stringp text)
                         (> (string-bytes text) (length text))
                         (nelisp-gui-pango--natural-cjk-width text))))
    (nelisp-gui-xcb-call "pango_layout_set_font_description" [:void :pointer :pointer] layout desc)
    (nelisp-gui-pango--text layout text r)
    (let ((size (nelisp-gui-pango--size layout r)))
      (if cjk-width (cons cjk-width (cdr size)) size))))

(defun nelisp-gui-pango-measure (_r text)
  "Measure the realized grid-aligned Pango run, including fallback and tabs."
  (cons (* (emacs-frame-pixels-string-columns text emacs-redisplay-default-tab-width)
           nelisp-gui-pango-cell-width)
        nelisp-gui-pango-line-height))

(defun nelisp-gui-pango--font-height (family pixel-size weight style)
  "Return Pango's realized row height for FAMILY at PIXEL-SIZE."
  (let* ((key (list family pixel-size weight style nelisp-gui-pango-dpi))
         (cached (gethash key nelisp-gui-pango--font-height-cache 'missing)))
    (if (not (eq cached 'missing)) cached
      (let* ((metrics (nelisp-gui-pango--layout-font-metrics
                       (or family nelisp-gui-pango-font) pixel-size weight style))
             (height (max 1 (nth 1 metrics))))
        (puthash key height nelisp-gui-pango--font-height-cache)
        height))))

(defun nelisp-gui-pango--font-baseline (family pixel-size)
  "Return the baseline of FAMILY at PIXEL-SIZE, in pixels from its top.
The size is taken in whole pixels, as GNU Emacs opens a font."
  (let* ((size (float (max 1 (floor pixel-size))))
         (key (list :baseline family size nelisp-gui-pango-dpi)))
    (or (gethash key nelisp-gui-pango--font-height-cache)
        (puthash key (nth 2 (nelisp-gui-pango--layout-font-metrics
                             (or family nelisp-gui-pango-font) size 400 0))
                 nelisp-gui-pango--font-height-cache))))

;;; Canvas images.

(defvar nelisp-gui-pango--row-paint-pixels)
(declare-function emacs-cc-image-1-canvas-release-all "emacs-cc-image-1")
(declare-function ptr-read-u32 "ext:nelisp-runtime" (pointer offset))
(declare-function ptr-read-u8 "ext:nelisp-runtime" (&rest arguments))
(declare-function emacs-cc-image-1-canvas-entry "emacs-cc-image-1")
(declare-function emacs-cc-image-1-image-metrics "emacs-cc-image-1")
;; emacs-cc-image-1.el owns these.
(defvar emacs-cc-image-1-canvas-release-function)
(defvar emacs-cc-image-1-canvas-changed-function)
(defvar emacs-cc-image-1-decode-function)
(defvar emacs-cc-image-1-type-function)
(defvar emacs-cc-image-1-background-function)

(defvar nelisp-gui-pango--text-ascent nil
  "The default font's ascent while a row is painted on its own baseline.")

(defvar nelisp-gui-pango--dirty-images nil
  "Image specifications refreshed since the last paint.")

(defvar nelisp-gui-pango--cursor-image nil
  "Nil, or (SPEC X Y WIDTH HEIGHT) of the box cursor drawn on an image.")

(defun nelisp-gui-pango--release-canvas-surface (entry)
  "Destroy the Cairo surface of canvas ENTRY before its pixels are freed."
  (let ((surface (aref entry 4)))
    (when surface
      (nelisp-gui-xcb-call "cairo_surface_destroy" [:void :pointer] surface)
      (aset entry 4 nil))))

(defun nelisp-gui-pango--canvas-changed (image)
  "Arrange for IMAGE to be painted again at the next redisplay."
  (unless (memq image nelisp-gui-pango--dirty-images)
    (push image nelisp-gui-pango--dirty-images))
  (when (boundp 'nelisp-gui-frontend--paint-needed)
    (setq nelisp-gui-frontend--paint-needed t)))

(setq emacs-cc-image-1-canvas-release-function
      #'nelisp-gui-pango--release-canvas-surface
      emacs-cc-image-1-canvas-changed-function
      #'nelisp-gui-pango--canvas-changed)

(defun nelisp-gui-pango--canvas-surface (entry)
  "Return the Cairo surface over the pixels of canvas ENTRY.
The format is RGB24: as GNU on screen, it ignores the alpha byte."
  (or (aref entry 4)
      (aset entry 4 (nl-ffi-libffi-call
                     "libcairo.so.2" "cairo_image_surface_create_for_data"
                     :pointer '(:pointer :sint32 :sint32 :sint32 :sint32)
                     (aref entry 3) 1 (aref entry 0) (aref entry 1)
                     (* 4 (aref entry 0))))))

(defun nelisp-gui-pango--image-box (spec x y baseline)
  "Return (LEFT TOP WIDTH HEIGHT) of the picture of SPEC in the glyph at X, Y.
BASELINE is that of the glyph's row, whose top is Y."
  (let* ((ascent (or nelisp-gui-pango--text-ascent nelisp-gui-pango-baseline))
         (metrics (emacs-cc-image-1-image-metrics
                   spec ascent (- nelisp-gui-pango-line-height ascent)
                   nelisp-gui-pango-cell-width)))
    (when metrics
      (list (+ x (nth 3 metrics))
            (+ y (- baseline (nth 2 metrics)) (nth 4 metrics))
            (nth 5 metrics) (nth 6 metrics)))))

(defun nelisp-gui-pango--draw-image (r spec box clip-x clip-y clip-width clip-height)
  "Draw the picture of SPEC in BOX on R, within the clip rectangle."
  (let ((entry (emacs-cc-image-1-canvas-entry spec))
        (cr (aref r 1)))
    (when (and entry box (> clip-width 0) (> clip-height 0))
      (let ((surface (and (aref entry 2)
                          (nelisp-gui-pango--canvas-surface entry))))
        (when surface
          (nelisp-gui-xcb-call "cairo_surface_mark_dirty" [:void :pointer]
                               surface))
        (nelisp-gui-xcb-fast-call "cairo_save" [:void :pointer] cr)
        (nelisp-gui-xcb-fast-call "cairo_new_path" [:void :pointer] cr)
        (nelisp-gui-pango--rect r clip-x clip-y clip-width clip-height)
        (nelisp-gui-pango--rect-clip cr)
        (nelisp-gui-pango--rect r (nth 0 box) (nth 1 box) (nth 2 box) (nth 3 box))
        (nelisp-gui-pango--rect-clip cr)
        (if (not surface)
            (nelisp-gui-pango--draw-image-box
             r (nth 0 box) (nth 1 box) (nth 2 box) (nth 3 box))
          (nelisp-gui-xcb-fast-call
           "cairo_translate" [:void :pointer :double :double]
           cr (float (nth 0 box)) (float (nth 1 box)))
          (unless (and (= (nth 2 box) (aref entry 0))
                       (= (nth 3 box) (aref entry 1)))
            (nelisp-gui-xcb-call "cairo_scale" [:void :pointer :double :double]
                                 cr (/ (float (nth 2 box)) (aref entry 0))
                                 (/ (float (nth 3 box)) (aref entry 1))))
          (nelisp-gui-xcb-call "cairo_set_source_surface"
                               [:void :pointer :pointer :double :double]
                               cr surface 0.0 0.0)
          ;; As in GNU image.c: smooth only when shrinking unless
          ;; :transform-smoothing says otherwise.
          (unless (and (= (nth 2 box) (aref entry 0))
                       (= (nth 3 box) (aref entry 1)))
            (let ((smoothing (if (plist-member (cdr spec) :transform-smoothing)
                                 (plist-get (cdr spec) :transform-smoothing)
                               (or (< (nth 2 box) (aref entry 0))
                                   (< (nth 3 box) (aref entry 1))))))
              (nelisp-gui-xcb-call
               "cairo_pattern_set_filter" [:void :pointer :sint32]
               (nelisp-gui-xcb-call "cairo_get_source" [:pointer :pointer] cr)
               ;; CAIRO_FILTER_GOOD or CAIRO_FILTER_NEAREST.
               (if (not smoothing) 3
                 (if (eq (plist-get (cdr spec) :type) (quote canvas)) 1 2)))))
          (nelisp-gui-xcb-fast-call "cairo_paint" [:void :pointer] cr))
        (nelisp-gui-xcb-fast-call "cairo_restore" [:void :pointer] cr)))))

;;; Image decoding with the libraries GTK already brings in.

(defvar nelisp-gui-pango--image-types (make-hash-table :test 'eq)
  "Image type to t or `none', whether gdk-pixbuf can load it.")

(defun nelisp-gui-pango--gdk (library name result arguments &rest values)
  "Call NAME of LIBRARY returning RESULT, with ARGUMENTS typed VALUES."
  (require 'nl-ffi-libffi)
  (apply #'nl-ffi-libffi-call library name result arguments values))

(defun nelisp-gui-pango--pixbuf (name result arguments &rest values)
  (apply #'nelisp-gui-pango--gdk
         "libgdk_pixbuf-2.0.so.0" name result arguments values))

(defun nelisp-gui-pango--cairo-image (name result arguments &rest values)
  (apply #'nelisp-gui-pango--gdk "libcairo.so.2" name result arguments values))

(defmacro nelisp-gui-pango--with-memory (bindings &rest body)
  "Bind each (NAME SIZE) of BINDINGS to the address of fresh memory in BODY."
  (let ((owners (mapcar (lambda (_binding) (gensym)) bindings)))
    `(progn
       (require 'nl-ffi-memory)
       (let* ,(apply #'append
                     (cl-mapcar (lambda (owner binding)
                                  `((,owner (nl-ffi-memory-allocate
                                             ,(cadr binding)))
                                    (,(car binding)
                                     (nl-ffi-memory-address ,owner))))
                                owners bindings))
         (unwind-protect
             (progn ,@body)
           ,@(mapcar (lambda (owner) `(nl-ffi-memory-release ,owner))
                     owners))))))

(defun nelisp-gui-pango--c-bytes (address)
  "Return the NUL-terminated string at ADDRESS."
  (let ((bytes nil) (i 0) byte)
    (while (and (< i 1024) (> (setq byte (ptr-read-u8 address i)) 0))
      (push byte bytes)
      (setq i (1+ i)))
    (decode-coding-string (apply #'unibyte-string (nreverse bytes)) 'utf-8)))

(defun nelisp-gui-pango--image-type-p (type)
  "Return non-nil when a gdk-pixbuf loader for image TYPE is installed."
  (let ((kept (gethash type nelisp-gui-pango--image-types)))
    (unless kept
      (let ((name (symbol-name (if (eq type 'pbm) 'pnm type))))
        (nelisp-gui-pango--with-memory ((text (1+ (length name))))
          (ptr-write-bytes text (concat name "\0"))
          (let ((loader (nelisp-gui-pango--pixbuf
                         "gdk_pixbuf_loader_new_with_type"
                         :pointer '(:pointer :pointer) text 0)))
            (if (= loader 0)
                (setq kept 'none)
              (setq kept t)
              (nelisp-gui-pango--pixbuf
               "gdk_pixbuf_loader_close" :sint32 '(:pointer :pointer)
               loader 0)
              (nelisp-gui-pango--gdk "libgobject-2.0.so.0" "g_object_unref"
                                     :void '(:pointer) loader))))
        (puthash type kept nelisp-gui-pango--image-types)))
    (eq kept t)))

(defun nelisp-gui-pango--publish-image-types ()
  "Set `image-types' to the types that can be shown."
  (when (boundp 'image-types)
    (let ((types (list 'canvas)))
      (dolist (type '(pbm svg xpm tiff gif jpeg png))
        (when (nelisp-gui-pango--image-type-p type)
          (push type types)))
      (setq image-types types))))

(defun nelisp-gui-pango--max-image-p (width height max-size)
  "Return non-nil when WIDTH by HEIGHT is within MAX-SIZE."
  (cond ((integerp max-size) (and (<= width max-size) (<= height max-size)))
        ((floatp max-size)
         (let ((w (or (and (fboundp 'frame-pixel-width)
                           (ignore-errors (frame-pixel-width)))
                      1024))
               (h (or (and (fboundp 'frame-pixel-height)
                           (ignore-errors (frame-pixel-height)))
                      768)))
           (and (<= width (* max-size (max w 1024)))
                (<= height (* max-size (max h 768))))))
        (t t)))

(defun nelisp-gui-pango--composite-image (pixbuf width height background)
  "Return a Cairo surface holding PIXBUF, WIDTH by HEIGHT.
BACKGROUND is a list of 8-bit channels painted under it, or nil to
keep transparent pixels."
  (let* ((surface (nelisp-gui-pango--cairo-image
                   "cairo_image_surface_create"
                   :pointer '(:sint32 :sint32 :sint32)
                   ;; CAIRO_FORMAT_ARGB32 or CAIRO_FORMAT_RGB24.
                   (if background 1 0) width height))
         (cr (nelisp-gui-pango--cairo-image
              "cairo_create" :pointer '(:pointer) surface)))
    (when background
      (nelisp-gui-pango--cairo-image
       "cairo_set_source_rgb" :void '(:pointer :double :double :double)
       cr (/ (nth 0 background) 255.0) (/ (nth 1 background) 255.0)
       (/ (nth 2 background) 255.0))
      (nelisp-gui-pango--cairo-image "cairo_paint" :void '(:pointer) cr))
    ;; Premultiplies in C and, unlike the GDK surface helper, needs no
    ;; display.
    (nelisp-gui-pango--gdk
     "libgdk-3.so.0" "gdk_cairo_set_source_pixbuf"
     :void '(:pointer :pointer :double :double) cr pixbuf 0.0 0.0)
    (nelisp-gui-pango--cairo-image "cairo_paint" :void '(:pointer) cr)
    (nelisp-gui-pango--cairo-image "cairo_destroy" :void '(:pointer) cr)
    surface))

(defun nelisp-gui-pango--decode-image (file _type background composite max-size)
  "Decode the image FILE of TYPE into a Cairo surface.
Return (WIDTH HEIGHT SURFACE) or (error . REASON).  The size is read
from the header and checked against MAX-SIZE before any pixel is
allocated.  With COMPOSITE, transparent pixels get BACKGROUND."
  (let ((name (encode-coding-string file 'utf-8)))
    (nelisp-gui-pango--with-memory ((path (1+ (length name)))
                                    (sizes 8) (failure 8))
      (ptr-write-bytes path (concat name "\0"))
      (ptr-write-u64 sizes 0 0)
      (ptr-write-u64 failure 0 0)
      (let* ((format (nelisp-gui-pango--pixbuf
                      "gdk_pixbuf_get_file_info"
                      :pointer '(:pointer :pointer :pointer)
                      path sizes (+ sizes 4)))
             (width (ptr-read-u32 sizes 0))
             (height (ptr-read-u32 sizes 4)))
        (cond
         ((or (= format 0) (< width 1) (< height 1)
              (>= width 2147483648) (>= height 2147483648))
          (cons 'error "unrecognized or truncated data"))
         ((or (> width 32767) (> height 32767)
              (not (nelisp-gui-pango--max-image-p width height max-size)))
          (cons 'error 'size))
         (t
          (let ((pixbuf (nelisp-gui-pango--pixbuf
                         "gdk_pixbuf_new_from_file"
                         :pointer '(:pointer :pointer) path failure)))
            (if (= pixbuf 0)
                (let ((record (ptr-read-u64 failure 0)))
                  (if (= record 0)
                      (cons 'error "cannot load")
                    (prog1 (cons 'error (nelisp-gui-pango--c-bytes
                                         (ptr-read-u64 record 8)))
                      (nelisp-gui-pango--gdk "libglib-2.0.so.0" "g_error_free"
                                             :void '(:pointer) record))))
              (let ((surface nil))
                (setq width (nelisp-gui-pango--pixbuf
                             "gdk_pixbuf_get_width" :sint32 '(:pointer) pixbuf)
                      height (nelisp-gui-pango--pixbuf
                              "gdk_pixbuf_get_height"
                              :sint32 '(:pointer) pixbuf))
                (setq surface
                      (nelisp-gui-pango--composite-image
                       pixbuf width height
                       (and composite
                            (if (stringp background)
                                (nelisp-gui-pango--color background
                                                         '(255 255 255))
                              (or background '(255 255 255))))))
                (nelisp-gui-pango--gdk "libgobject-2.0.so.0" "g_object_unref"
                                       :void '(:pointer) pixbuf)
                (list width height surface))))))))))

(defun nelisp-gui-pango--image-background ()
  "Return the channels of the frame background."
  (let ((frame (nelisp-gui-pango--current-frame)))
    (or (nelisp-gui-pango--face-color 'default :background frame)
        (nelisp-gui-pango--configured-color
         'background-color nelisp-gui-pango-background
         nelisp-gui-pango--default-background))))

(setq emacs-cc-image-1-decode-function #'nelisp-gui-pango--decode-image
      emacs-cc-image-1-type-function #'nelisp-gui-pango--image-type-p
      emacs-cc-image-1-background-function
      #'nelisp-gui-pango--image-background)

(defun nelisp-gui-pango--draw-image-box (r x y width height)
  "Draw the empty box of an image that did not load."
  (nelisp-gui-pango--source
   r (nelisp-gui-pango--color
      (nelisp-gui-pango--configured-color
       'foreground-color nelisp-gui-pango-foreground
       nelisp-gui-pango--default-foreground)
      '(0 0 0)))
  (nelisp-gui-xcb-fast-call "cairo_new_path" [:void :pointer] (aref r 1))
  (nelisp-gui-pango--rect r x y width 1)
  (nelisp-gui-pango--rect r x (+ y height -1) width 1)
  (nelisp-gui-pango--rect r x y 1 height)
  (nelisp-gui-pango--rect r (+ x width -1) y 1 height)
  (nelisp-gui-xcb-fast-call "cairo_fill" [:void :pointer] (aref r 1)))

(defun nelisp-gui-pango--rect-clip (cr)
  "Clip CR to its current path."
  (nelisp-gui-xcb-fast-call "cairo_clip" [:void :pointer] cr))

(defun nelisp-gui-pango--draw-image-cursor (r spec x y width height box)
  "Draw the box cursor on the image SPEC, whose glyph is at X, Y.
The glyph is WIDTH by HEIGHT and its picture BOX.  GNU fills what the
glyph leaves around the picture and outlines the picture."
  (let ((left (nth 0 box)) (top (nth 1 box)) (w (nth 2 box)) (h (nth 3 box))
        (color (nelisp-gui-pango--configured-color
                'cursor-color nelisp-gui-pango-cursor-color
                nelisp-gui-pango--default-cursor-color)))
    (nelisp-gui-pango--source r color)
    (nelisp-gui-xcb-fast-call "cairo_new_path" [:void :pointer] (aref r 1))
    (nelisp-gui-pango--rect r x y width height)
    (nelisp-gui-xcb-fast-call "cairo_fill" [:void :pointer] (aref r 1))
    (nelisp-gui-pango--draw-image r spec box x y width height)
    (nelisp-gui-pango--source r color)
    (nelisp-gui-pango--rect r left top (min w (- (+ x width) left)) 1)
    (nelisp-gui-pango--rect r left (+ top h -1) (min w (- (+ x width) left)) 1)
    (nelisp-gui-pango--rect r left top 1 h)
    (when (<= (+ left w) (+ x width))
      (nelisp-gui-pango--rect r (+ left w -1) top 1 h))
    (nelisp-gui-xcb-fast-call "cairo_fill" [:void :pointer] (aref r 1))))

(defun nelisp-gui-pango--repaint-window-images (r handle window frame images)
  "Paint the pictures of IMAGES where the matrix of WINDOW shows them.
Return non-nil when something was drawn."
  (let* ((matrix (emacs-redisplay-glyph-matrix handle window))
         (drawn nil))
    (when matrix
      (let* ((rows (emacs-redisplay-glyph-matrix-rows matrix))
             (offsets (emacs-redisplay-glyph-matrix-pixel-row-offsets matrix))
             (geometry (nelisp-gui-pango--window-geometry window frame))
             (edges (emacs-window-window-edges window))
             (text-left (plist-get geometry :text-left))
             (text-right (plist-get geometry :text-right))
             (buffer (emacs-window-window-buffer window))
             (bottom (- (plist-get geometry :bottom)
                        (if (or (eq window (bound-and-true-p
                                            emacs-minibuffer--window))
                                (null (buffer-local-value 'mode-line-format
                                                          buffer)))
                            0
                          nelisp-gui-pango-line-height)))
             (index 0))
        (while (< index (length rows))
          (let* ((row (aref rows index))
                 (glyphs (emacs-redisplay-glyph-row-glyphs row))
                 (used (min (length glyphs) (emacs-redisplay-glyph-row-used row)))
                 (column 0))
            (while (< column used)
              (let* ((glyph (aref glyphs column))
                     (spec (and glyph (emacs-redisplay-glyph-display-spec glyph))))
                (when (and spec (memq spec images))
                  (let* ((x (+ text-left
                               (emacs-redisplay-glyph-row-pixel-offset
                                row column nelisp-gui-pango-cell-width)))
                         (y (+ (emacs-frame-pixels-body-y
                                (+ (nth 1 edges) index) frame)
                               (if offsets (aref offsets index) 0)))
                         (width (emacs-redisplay-glyph-pixel-advance glyph))
                         (height (or (emacs-redisplay-glyph-row-pixel-height row)
                                     nelisp-gui-pango-line-height))
                         (box (nelisp-gui-pango--image-box
                               spec x y (nelisp-gui-pango--row-baseline row)))
                         (cursor nelisp-gui-pango--cursor-image))
                    (if (and cursor (eq (car cursor) spec)
                             (= (nth 1 cursor) x) (= (nth 2 cursor) y))
                        (nelisp-gui-pango--draw-image-cursor
                         r spec x y width (nth 4 cursor) box)
                      (nelisp-gui-pango--draw-image
                       r spec box x y
                       (min width (- text-right x))
                       (min height (- bottom y))))
                    (setq drawn t))))
              (setq column (1+ column))))
          (setq index (1+ index)))))
    drawn))

(defun nelisp-gui-pango--repaint-images (r handle)
  "Paint every refreshed image again and leave the rest of R alone."
  (let ((images nelisp-gui-pango--dirty-images)
        (frame (nelisp-gui-pango--current-frame))
        (drawn nil))
    (setq nelisp-gui-pango--dirty-images nil)
    (dolist (window (emacs-window-window-list))
      (when (nelisp-gui-pango--repaint-window-images r handle window frame images)
        (setq drawn t)))
    (when drawn
      (nelisp-gui-pango--finish-paint r))))

(defun nelisp-gui-pango--row-baseline (row)
  "Return the baseline of text ROW, that of its tallest font."
  (let ((baseline nelisp-gui-pango-baseline))
    (when (and (emacs-redisplay-glyph-row-pixel-height row)
               (not (memq (car-safe nelisp-gui-pango--row-input)
                          '(:mode :tab :header))))
      (let ((glyphs (emacs-redisplay-glyph-row-glyphs row)) (i 0)
            (used (emacs-redisplay-glyph-row-used row)) family size)
        (while (< i used)
          (let* ((glyph (aref glyphs i))
                 (glyph-size (and glyph
                                  (or (emacs-redisplay-glyph-pixel-size glyph)
                                      ;; A fallback font at the default size.
                                      (and (emacs-redisplay-glyph-pixel-family glyph)
                                           nelisp-gui-pango--realized-font-size)))))
            ;; A run of one font is asked for once.
            (when (and glyph-size
                       (not (and (eql glyph-size size)
                                 (equal family (emacs-redisplay-glyph-pixel-family glyph)))))
              (setq size glyph-size
                    family (emacs-redisplay-glyph-pixel-family glyph)
                    baseline (max baseline
                                  (nelisp-gui-pango--font-baseline family size))))
            (let ((display (and glyph
                                (emacs-redisplay-glyph-display-spec glyph))))
              (when (eq (car-safe display) 'image)
                (let ((metrics (emacs-cc-image-1-image-metrics
                                display nelisp-gui-pango-baseline
                                (- nelisp-gui-pango-line-height
                                   nelisp-gui-pango-baseline)
                                nelisp-gui-pango-cell-width)))
                  (when metrics
                    (setq baseline (max baseline (nth 2 metrics))))))))
          (setq i (1+ i)))))
    baseline))

(defun nelisp-gui-pango--font-width (family pixel-size weight style)
  "Return Pango's realized monospace advance for FAMILY at PIXEL-SIZE."
  (let* ((key (list family pixel-size weight style nelisp-gui-pango-dpi))
         (cached (gethash key nelisp-gui-pango--font-width-cache 'missing)))
    (if (not (eq cached 'missing)) cached
      (let* (;; GNU's display-cell advance uses the effective integer pixel
             ;; size even though Pango shapes the row at its fractional size.
             (advance-size (max 1 (floor pixel-size)))
             (metrics (nelisp-gui-pango--layout-font-metrics
                       (or family nelisp-gui-pango-font) advance-size weight style))
             (width (max 1 (nth 0 metrics))))
        (puthash key width nelisp-gui-pango--font-width-cache)
        width))))

(defun nelisp-gui-pango--line-height (window position)
  "Return the realized pixel height of POSITION's displayed row in WINDOW."
  (let* ((handle nelisp-gui-frontend--redisplay)
         ;; The renderer's paint pass already built the pixel-aware matrix.
         ;; Rebuilding here outside that dynamic context would drop its face
         ;; metrics, so only realize a matrix on the first query.
         (matrix (and handle (emacs-redisplay-glyph-matrix handle window)))
         (matrix (or matrix
                     (and handle
                          (let ((emacs-redisplay--pixel-cell-width
                                 nelisp-gui-pango-cell-width))
                            (nelisp-gui-pango--redisplay-window-matrix
                             handle window)))))
         (point (or position (emacs-window-window-point window)))
         (cursor (and matrix (emacs-redisplay--cursor-for-point matrix point)))
         (row (and cursor (aref (emacs-redisplay-glyph-matrix-rows matrix)
                                (car cursor)))))
    (or (and row (emacs-redisplay-glyph-row-pixel-height row))
        nelisp-gui-pango-line-height)))

(defun nelisp-gui-pango--row-y-correction (window row-index cell-y)
  "Return the delta from cached CELL-Y to WINDOW's current pixel row Y."
  (let* ((handle nelisp-gui-frontend--redisplay)
         (matrix (and handle (emacs-redisplay-glyph-matrix handle window)))
         (offsets (and matrix
                       (emacs-redisplay-glyph-matrix-pixel-row-offsets matrix))))
    (when (and offsets (integerp row-index)
               (<= 0 row-index) (< row-index (length offsets)))
      (let* ((frame (nelisp-gui-pango--current-frame))
             (edges (emacs-window-window-edges window))
             (body-top (emacs-frame-pixels-body-y (nth 1 edges) frame))
             (default-height (emacs-frame-frame-char-height frame))
             (expected (+ body-top (* row-index default-height)
                          (aref offsets row-index))))
        (- expected cell-y)))))

(defun nelisp-gui-pango--matrix-stale-for-point-query-p (matrix window buffer)
  "Return non-nil when MATRIX cannot answer a current point query."
  (let ((fingerprint (and matrix
                           (emacs-redisplay-glyph-matrix-fingerprint matrix))))
    (or (not (and (vectorp fingerprint) (> (length fingerprint) 27)))
        (not (eq buffer (aref fingerprint 0)))
        (not (= (emacs-window-window-start window) (aref fingerprint 6)))
        (not (= (emacs-window-window-width window) (aref fingerprint 8)))
        (not (= (emacs-window-window-height window) (aref fingerprint 9)))
        (not (equal emacs-redisplay--face-generation (aref fingerprint 24)))
        ;; The signature is nil unless the painter's cell width is bound, which
        ;; made every query outside a paint rebuild the matrix.
        (not (equal (let ((emacs-redisplay--pixel-cell-width
                           nelisp-gui-pango-cell-width))
                      (emacs-redisplay--pixel-default-face-signature))
                    (aref fingerprint 27)))
        (if (emacs-redisplay--standard-buffer-p buffer)
            (with-current-buffer buffer
              (or (/= (buffer-size) (aref fingerprint 1))
                  (/= (point-min) (aref fingerprint 3))
                  (/= (point-max) (aref fingerprint 4))
                  (not (equal (buffer-modified-tick) (aref fingerprint 5)))))
          (or (/= (nelisp-ec-buffer-size buffer) (aref fingerprint 1))
              (not (equal
                    (list (nelisp-ec-buffer-text-tick buffer)
                          (or (emacs-buffer-buffer-chars-modified-tick buffer) 0))
                    (aref fingerprint 5))))))))

(defun nelisp-gui-pango--eol-cell-at-point
    (window position frame buffer row row-index used row-end input offsets default-height)
  "Return an EOL cell for a visible newline or accessible EOF, else nil."
  (when (and (eq (car-safe input) :source)
             (not (emacs-redisplay-glyph-row-right-truncated-p row))
             (or (and (integerp row-end) (= position (1- row-end))
                      (equal (emacs-redisplay--buffer-substring
                              buffer position (1+ position)) "\n"))
                 (and (integerp row-end) (= position row-end)
                      (let ((maximum
                             (cond
                              ((emacs-redisplay--standard-buffer-p buffer)
                               (with-current-buffer buffer (point-max)))
                              ((and (fboundp 'nelisp-ec-buffer-p)
                                    (nelisp-ec-buffer-p buffer)
                                    (fboundp 'nelisp-ec-point-max))
                               (let ((nelisp-ec--current-buffer buffer))
                                 (nelisp-ec-point-max))))))
                        (and (numberp maximum) (= position maximum))))))
    (let* ((geometry (nelisp-gui-pango--window-geometry window frame))
           (text-left (plist-get geometry :text-left))
           (text-right (plist-get geometry :text-right))
           (offset (if (fboundp 'emacs-redisplay-glyph-row-pixel-offset)
                       (emacs-redisplay-glyph-row-pixel-offset
                        row used nelisp-gui-pango-cell-width)
                     (* used nelisp-gui-pango-cell-width)))
           (x (+ text-left offset))
           (edges (emacs-window-window-edges window))
           (y (+ (emacs-frame-pixels-body-y (nth 1 edges) frame)
                 (* row-index default-height)
                 (if offsets (aref offsets row-index) 0)))
           (row-height (or (emacs-redisplay-glyph-row-pixel-height row)
                           default-height)))
      (when (and (<= text-left x) (<= x text-right))
        (list window position x y 0 row-height used row-index "" 0)))))

(defun nelisp-gui-pango--cell-at-point (window position)
  "Return a current pixel cell for POSITION in WINDOW without painting."
  (let* ((handle nelisp-gui-frontend--redisplay)
         (buffer (emacs-window-window-buffer window))
         (frame (nelisp-gui-pango--current-frame))
         (matrix (and handle (emacs-redisplay-glyph-matrix handle window))))
    (when (and handle (nelisp-gui-pango--matrix-stale-for-point-query-p
                       matrix window buffer))
      (setq matrix (nelisp-gui-pango--refresh-window-matrix window)))
    (when matrix
      (let ((cursor (emacs-redisplay--cursor-for-point matrix position)))
        (when cursor
          (let* ((row-index (car cursor))
                 (column (cdr cursor))
                 (row (aref (emacs-redisplay-glyph-matrix-rows matrix) row-index))
                 (glyphs (emacs-redisplay-glyph-row-glyphs row))
                 (used (emacs-redisplay-glyph-row-used row))
                 (input (let ((inputs (emacs-redisplay-glyph-matrix-line-cache matrix)))
                          (and inputs (< row-index (length inputs))
                               (aref inputs row-index))))
                 (row-end (emacs-redisplay-glyph-row-end-pos row))
                 (row-start (emacs-redisplay-glyph-row-start-pos row))
                 (delta (emacs-redisplay-glyph-row-pos-delta row))
                 (default-height (emacs-frame-frame-char-height frame))
                 (offsets (emacs-redisplay-glyph-matrix-pixel-row-offsets matrix))
                 (escape-before
                  (and (= column used) (integerp row-start) (> position row-start)
                       (emacs-redisplay--standard-buffer-p buffer)
                       (with-current-buffer buffer
                         (let ((char (char-before position)))
                           (and char (emacs-redisplay--control-escape
                                      char t (not enable-multibyte-characters))))))))
            (when (not (memq (car-safe input) '(:header :mode)))
              (or (and escape-before
                       (nelisp-gui-pango--eol-cell-at-point
                        window position frame buffer row row-index used row-end
                        '(:source) offsets default-height))
                  (and (= column used)
                       (let ((i 0) (found nil))
                         (let ((source (and (eq (car-safe input) :source)
                                            (caadr input))))
                           (when (and (stringp source)
                                      (> (string-bytes source) (length source)))
                             (while (and (< i used) (not found))
                               (let ((glyph (aref glyphs i)))
                                 (when (and glyph
                                            (emacs-redisplay-glyph-pixel-advance glyph)
                                            (let ((char (emacs-redisplay-glyph-char glyph)))
                                              (and (integerp char) (>= char #x2e80)
                                                   (emacs-redisplay--cjk-character-p
                                                    char))))
                                   (setq found t)))
                               (setq i (1+ i))))
                         found))
                       (nelisp-gui-pango--eol-cell-at-point
                        window position frame buffer row row-index used row-end
                        input offsets default-height))
                  (when (< column used)
                    (let* ((glyph (aref glyphs column))
                     (raw-position (and glyph (emacs-redisplay-glyph-buf-pos glyph)))
                     (glyph-position (and raw-position (+ raw-position delta)))
                     (glyph-text (and glyph (nelisp-gui-pango-glyph-text glyph)))
                     (span (if glyph (max 1 (emacs-redisplay-glyph-width glyph)) 1))
                     (pixel-offset
                      (if (fboundp 'emacs-redisplay-glyph-row-pixel-offset)
                          (emacs-redisplay-glyph-row-pixel-offset
                           row column nelisp-gui-pango-cell-width)
                        (* column nelisp-gui-pango-cell-width)))
                     (pixel-width
                      (or (and glyph (emacs-redisplay-glyph-pixel-advance glyph))
                          (* span nelisp-gui-pango-cell-width)))
                     (geometry (nelisp-gui-pango--window-geometry window frame))
                     (text-left (plist-get geometry :text-left))
                     (text-right (plist-get geometry :text-right))
                     (x (+ text-left pixel-offset))
                     (edges (emacs-window-window-edges window))
                     (y (+ (emacs-frame-pixels-body-y (nth 1 edges) frame)
                           (* row-index default-height)
                           (if offsets (aref offsets row-index) 0)))
                     (row-height (or (emacs-redisplay-glyph-row-pixel-height row)
                                     default-height)))
                (when (and glyph-position glyph-text row-start
                           (>= position glyph-position)
                           (< position (+ glyph-position (length glyph-text)))
                           (>= x text-left)
                           (<= (+ x pixel-width) text-right))
                  (list window glyph-position x y pixel-width row-height
                        column row-index glyph-text
                        (- glyph-position (+ row-start delta))))))))))))))

(defun nelisp-gui-pango-provider (operation &rest args)
  (cond ((eq operation :measure) (nelisp-gui-pango-measure nelisp-gui-frontend--renderer (car args)))
        ((eq operation :measure-natural)
         (nelisp-gui-pango-natural-size nelisp-gui-frontend--renderer (car args)))
        ((eq operation :cells) (nelisp-gui-pango--ensure-cells nelisp-gui-frontend--renderer))
        ((eq operation :cell-at-point)
         (nelisp-gui-pango--cell-at-point (car args) (cadr args)))
        ((eq operation :refresh-window-matrix)
         (nelisp-gui-pango--refresh-window-matrix (car args)))
        ((eq operation :rows) (nelisp-gui-pango--ensure-rows nelisp-gui-frontend--renderer))
        ((eq operation :window-geometry)
         (nelisp-gui-pango--window-geometry (car args) (cadr args)))
        ((eq operation :font-height)
         (nelisp-gui-pango--font-height (nth 0 args) (nth 1 args)
                                        (nth 2 args) (nth 3 args)))
        ((eq operation :font-width)
         (nelisp-gui-pango--font-width (nth 0 args) (nth 1 args)
                                       (nth 2 args) (nth 3 args)))
        ((eq operation :line-height)
         (nelisp-gui-pango--line-height (car args) (cadr args)))
        ((eq operation :row-y-correction)
         (nelisp-gui-pango--row-y-correction (nth 0 args) (nth 1 args)
                                             (nth 2 args)))
        (t (error "Unknown pixel query %S" operation))))

(defun nelisp-gui-pango-open (xcb cols lines &optional frame)
  "Create process-local surface/context/layout/font owners, after cold-load."
  (setq frame (or frame (emacs-frame-selected-frame)))
  (dolist (lib '("libcairo.so.2" "libpangocairo-1.0.so.0" "libgobject-2.0.so.0"))
    (ffi:library lib))
  (nelisp-gui-pango--publish-frame-colors)
  (unless nelisp-gui-pango--realized-font-size
    (let ((dpi (or (nelisp-gui-pango--frame-parameter 'dpi)
                   nelisp-gui-pango-dpi 96)))
      (setq nelisp-gui-pango--realized-font-size
            (* nelisp-gui-pango-font-size (/ dpi 96.0)))))
  (let ((r (vector 0 0 0 0 nil cols lines xcb
                   nil nil nil (make-vector 4 nil) nil nil
                   (vector (make-hash-table :test #'equal) 0
                   (make-hash-table :test #'equal) 0)
                   nil)) (complete nil))
    (unwind-protect
        (progn
          (ignore-errors (nelisp-gui-pango--publish-image-types))
          (aset r 0 (nl-ffi-libffi-call "libcairo.so.2" "cairo_xcb_surface_create" :pointer
                                        '(:pointer :uint32 :pointer :sint32 :sint32)
                                        (aref xcb 0) (aref xcb 1) (aref xcb 2)
                                        (emacs-frame-frame-pixel-width frame)
                                        (emacs-frame-frame-pixel-height frame)))
          (unless (= 0 (nelisp-gui-xcb-call "cairo_surface_status" [:sint32 :pointer] (aref r 0)))
            (error "Cairo XCB surface rejected visual"))
          (aset r 1 (nelisp-gui-xcb-call "cairo_create" [:pointer :pointer] (aref r 0)))
          (aset r 2 (nelisp-gui-xcb-call "pango_cairo_create_layout" [:pointer :pointer] (aref r 1)))
          (let ((o (nl-ffi-memory-cstring nelisp-gui-pango-font)))
            (unwind-protect
                (aset r 3 (nelisp-gui-xcb-call "pango_font_description_from_string" [:pointer :pointer]
                                               (nl-ffi-memory-address o)))
              (nl-ffi-memory-release o)))
          (nelisp-gui-xcb-call "pango_font_description_set_absolute_size" [:void :pointer :double]
                               (aref r 3) (* 1024.0 nelisp-gui-pango--realized-font-size))
          (nelisp-gui-xcb-call "pango_layout_set_font_description" [:void :pointer :pointer]
                               (aref r 2) (aref r 3))
          ;; Editor layout owns wrapping; Pango shapes only the supplied run.
          (nelisp-gui-xcb-call "pango_layout_set_single_paragraph_mode" [:void :pointer :sint32]
                               (aref r 2) 1)
          (setq complete t) r)
      (unless complete (nelisp-gui-pango-close r)))))

(defvar nelisp-gui-pango--color-channels-cache (make-hash-table :test #'equal)
  "Color name -> Cairo channels, or `none' when Pango does not know the name.")

(defun nelisp-gui-pango--color-channels (name)
  "Return the Cairo channels of color NAME, or nil when Pango does not know it.
Pango's answer for a name never changes, and asking it allocates FFI
memory, so each name is asked once; a mode-line box color is drawn on
every cursor key."
  (let ((kept (gethash name nelisp-gui-pango--color-channels-cache)))
    (if kept
        (and (not (eq kept 'none)) kept)
      (let* ((answered nil)
             (rgb (condition-case nil
                      (prog1 (nelisp-gui-pango-color-values name)
                        (setq answered t))
                    (error nil)))
             (channels (and rgb (mapcar (lambda (channel) (/ (+ channel 128) 257))
                                        rgb))))
        ;; Only Pango's own answer is kept; a failed call is asked again.
        (when answered
          (puthash (copy-sequence name) (or channels 'none)
                   nelisp-gui-pango--color-channels-cache))
        channels))))

(defun nelisp-gui-pango--color (value default)
  "Translate the shared realized-face color vocabulary into Cairo channels."
  (cond
   ((and (consp value) (eq (car value) 'rgb)) (cdr value))
   ((stringp value)
    (or (nelisp-gui-pango--color-channels value) default))
   ((or (null value) (eq value 'default)) default)
   ((consp value)
    (let ((n (cadr value)))
      (cond ((< n 16) (nth n '((0 0 0) (205 0 0) (0 205 0) (205 205 0)
                               (0 0 238) (205 0 205) (0 205 205) (229 229 229)
                               (127 127 127) (255 0 0) (0 255 0) (255 255 0)
                               (92 92 255) (255 0 255) (0 255 255) (255 255 255))))
            ((>= n 232) (let ((v (+ 8 (* 10 (- n 232))))) (list v v v)))
            (t (let ((v (- n 16)) (levels [0 95 135 175 215 255]))
                 (list (aref levels (/ v 36)) (aref levels (% (/ v 6) 6)) (aref levels (% v 6))))))))
   (t (or (cdr (assq value '((black 0 0 0) (red 205 0 0) (green 0 205 0)
                             (yellow 205 205 0) (blue 0 0 238) (magenta 205 0 205)
                             (cyan 0 205 205) (white 229 229 229)
                             (bright-black 127 127 127) (bright-red 255 0 0)
                             (bright-green 0 255 0) (bright-yellow 255 255 0)
                             (bright-blue 92 92 255) (bright-magenta 255 0 255)
                             (bright-cyan 0 255 255) (bright-white 255 255 255)))) default))))

(defun nelisp-gui-pango--face-color (face attribute frame)
  "Return FACE's effective ATTRIBUTE as Cairo RGB for the selected frame."
  (let ((value (and (fboundp 'face-attribute)
                    (condition-case nil
                        (face-attribute face attribute frame t)
                      (error nil)))))
    (cond
     ((and (consp value) (eq (car value) 'rgb)) (cdr value))
     ((stringp value)
      (let ((rgb (condition-case nil
                     (nelisp-gui-pango-color-values value)
                   (error nil))))
        (and rgb (mapcar (lambda (channel) (/ (+ channel 128) 257)) rgb))))
     ((symbolp value)
      (let ((rgb (condition-case nil
                     (nelisp-gui-pango-color-values (symbol-name value))
                   (error nil))))
        (and rgb (mapcar (lambda (channel) (/ (+ channel 128) 257)) rgb))))
     ((listp value) (nelisp-gui-pango--color value nil))
     (t nil))))

(defun nelisp-gui-pango--fringe-background (frame)
  "Return FRAME's active fringe background, following face inheritance."
  (or (nelisp-gui-pango--face-color 'fringe :background frame)
      (nelisp-gui-pango--face-color 'default :background frame)
      (nelisp-gui-pango--configured-color
       'background-color nelisp-gui-pango-background
       nelisp-gui-pango--default-background)))

(defvar nelisp-gui-pango--hover nil
  "Pointer position (X . Y) in physical pixels for mouse-face highlighting.")

(defun nelisp-gui-pango--mode-line-hover (r row left y)
  "Box the mode-line element under the pointer, as GNU's mouse-face
`mode-line-highlight' (a raised button box) does.  ROW is the mode-line
glyph row drawn from pixel LEFT at pixel Y."
  (let ((hover nelisp-gui-pango--hover)
        (cell nelisp-gui-pango-cell-width)
        (line nelisp-gui-pango-line-height))
    (when (and hover (>= (cdr hover) y) (< (cdr hover) (+ y line))
               (>= (car hover) left))
      (let* ((glyphs (emacs-redisplay-glyph-row-glyphs row))
             (used (emacs-redisplay-glyph-row-used row))
             (col (/ (- (car hover) left) cell))
             (glyph (and (< col used) (aref glyphs col)))
             (face (and glyph (emacs-redisplay-glyph-mouse-face glyph))))
        (when face
          (let ((start col) (end col))
            (while (and (> start 0)
                        (let ((g (aref glyphs (1- start))))
                          (and g (eq (emacs-redisplay-glyph-mouse-face g) face))))
              (setq start (1- start)))
            (while (and (< (1+ end) used)
                        (let ((g (aref glyphs (1+ end))))
                          (and g (eq (emacs-redisplay-glyph-mouse-face g) face))))
              (setq end (1+ end)))
            (let ((x0 (+ left (* start cell))) (x1 (+ left (* (1+ end) cell)))
                  (cr (aref r 1)))
              ;; released-button: light top/left edges, dark bottom/right.
              (nelisp-gui-pango--source r '(250 250 250))
              (nelisp-gui-pango--rect r x0 y (- x1 x0) 1)
              (nelisp-gui-pango--rect r x0 y 1 line)
              (nelisp-gui-xcb-call "cairo_fill" [:void :pointer] cr)
              (nelisp-gui-pango--source r '(102 102 102))
              (nelisp-gui-pango--rect r x0 (+ y line -1) (- x1 x0) 1)
              (nelisp-gui-pango--rect r (1- x1) y 1 line)
              (nelisp-gui-xcb-call "cairo_fill" [:void :pointer] cr))))))))

(defun nelisp-gui-pango--source (r color)
  (nelisp-gui-xcb-fast-call "cairo_set_source_rgb" [:void :pointer :double :double :double]
                       (aref r 1) (/ (nth 0 color) 255.0) (/ (nth 1 color) 255.0) (/ (nth 2 color) 255.0)))

(defun nelisp-gui-pango--finish-paint (r)
  "Flush R's drawing to the X server and signal a Cairo or XCB failure."
  (nelisp-gui-xcb-fast-call "cairo_surface_flush" [:void :pointer] (aref r 0))
  (unless (= 0 (nelisp-gui-xcb-fast-call "cairo_status" [:sint32 :pointer] (aref r 1)))
    (error "Cairo paint error"))
  (nelisp-gui-xcb-fast-call "xcb_flush" [:sint32 :pointer] (aref (aref r 7) 0))
  (nelisp-gui-xcb-check (aref r 7)))

(defun nelisp-gui-pango--closed-path (cr x1 y1 x2 y2 x3 y3 x4 y4)
  "Append the closed path through four corners to the Cairo context CR.
The scalar ABI carries these two-double calls without allocating libffi
argument mappings and encoding four doubles for every row/cursor rectangle."
  (nelisp-gui-xcb-fast-call "cairo_move_to" [:void :pointer :double :double] cr x1 y1)
  (nelisp-gui-xcb-fast-call "cairo_line_to" [:void :pointer :double :double] cr x2 y2)
  (nelisp-gui-xcb-fast-call "cairo_line_to" [:void :pointer :double :double] cr x3 y3)
  (nelisp-gui-xcb-fast-call "cairo_line_to" [:void :pointer :double :double] cr x4 y4)
  (nelisp-gui-xcb-fast-call "cairo_close_path" [:void :pointer] cr))

(defun nelisp-gui-pango--rect (r x y width height)
  "Append Cairo's equivalent closed rectangle using scalar double calls."
  (let ((left (float x)) (top (float y))
        (right (float (+ x width))) (bottom (float (+ y height))))
    (nelisp-gui-pango--closed-path
     (aref r 1) left top right top right bottom left bottom)))

(defun nelisp-gui-pango--frame-rect (r x y width height)
  "Append a one-pixel frame around the WIDTH by HEIGHT cell at X, Y.
The outer rectangle runs clockwise and the inner one counter-clockwise, so
Cairo's default nonzero fill leaves the inside empty.  This covers the same
pixels as four edge strips with half the scalar calls."
  (nelisp-gui-pango--rect r x y width height)
  (when (and (> width 2) (> height 2))
    (let ((left (float (1+ x))) (top (float (1+ y)))
          (right (float (+ x width -1))) (bottom (float (+ y height -1))))
      (nelisp-gui-pango--closed-path
       (aref r 1) left top left bottom right bottom right top))))

(defconst nelisp-gui-pango--right-curly-bitmap
  [#x3c #x3e #x03 #x27 #x3f #x3e #x3c #x3e]
  "GNU Emacs 31.1's 8 by 8 right-curly-arrow bitmap.")

(defconst nelisp-gui-pango--left-curly-bitmap
  [#x3c #x7c #xc0 #xe4 #xfc #x7c #x3c #x7c]
  "GNU Emacs 31.1's 8 by 8 left-curly-arrow bitmap.")

(defconst nelisp-gui-pango--right-truncation-bitmap
  [#x18 #x0c #x06 #x3f #x3f #x06 #x0c #x18]
  "GNU Emacs 31.1's 8 by 8 right truncation mark.")

(defconst nelisp-gui-pango--left-truncation-bitmap
  [#x18 #x30 #x60 #xfc #xfc #x60 #x30 #x18]
  "GNU Emacs 31.1's 8 by 8 left truncation mark.")

(defun nelisp-gui-pango--continuation-row-p (buffer row next-row)
  "Whether ROW visibly continues into NEXT-ROW in BUFFER."
  (let ((end (emacs-redisplay-glyph-row-end-pos row)))
    (and (emacs-redisplay--standard-buffer-p buffer)
         (emacs-redisplay-glyph-row-start-pos row)
         end next-row
         (emacs-redisplay-glyph-row-continuation-p next-row)
         (< (emacs-redisplay-glyph-row-start-pos row) end)
         (with-current-buffer buffer
           (and (<= (point-min) (1- end)) (<= end (point-max))
                (not (eq (aref (buffer-substring-no-properties (1- end) end) 0) ?\n)))))))

(defun nelisp-gui-pango--window-truncate-lines-p (window buffer)
  "Return whether WINDOW should truncate lines for this paint pass."
  (if (and (emacs-redisplay--window-xcb-p window)
           (emacs-window-window-parameter window 'minibuffer)
           (> (emacs-window-window-height window) 1)
           (boundp 'resize-mini-windows) resize-mini-windows)
      nil
    (or (if (emacs-redisplay--standard-buffer-p buffer)
            (buffer-local-value 'truncate-lines buffer)
          emacs-redisplay-truncate-lines)
        (emacs-redisplay--truncate-partial-width-p
         window (emacs-window-window-width window)))))

(defun nelisp-gui-pango--paint-curly-bitmap (r x y width height frame bitmap)
  "Paint BITMAP centered at X,Y, clipping pixels to WIDTH by HEIGHT."
  (let* ((origin-x (+ x (/ (- width 8) 2)))
         (origin-y (+ y (/ (- height 8) 2)))
         (color (or (nelisp-gui-pango--face-color 'fringe :foreground frame)
                    (nelisp-gui-pango--face-color 'default :foreground frame)
                    '(0 0 0))))
    (nelisp-gui-pango--source r color)
    (dotimes (row 8)
      (let ((bits (aref bitmap row)) (column 0)
            (pixel-y (+ origin-y row)))
        (when (and (<= y pixel-y) (< pixel-y (+ y height)))
          (while (< column 8)
            (while (and (< column 8)
                        (= 0 (logand bits (ash 1 (- 7 column)))))
              (setq column (1+ column)))
            (when (< column 8)
              (let ((start column))
                (while (and (< column 8)
                            (/= 0 (logand bits (ash 1 (- 7 column)))))
                  (setq column (1+ column)))
                (let ((left (max x (+ origin-x start)))
                      (right (min (+ x width) (+ origin-x column))))
                  (when (< left right)
                    (nelisp-gui-pango--rect r left pixel-y
                                            (- right left) 1)))))))))
    (nelisp-gui-xcb-fast-call "cairo_fill" [:void :pointer] (aref r 1))))

(defun nelisp-gui-pango--paint-right-curly (r x y width height frame)
  "Paint GNU's centered right continuation bitmap at X,Y."
  (nelisp-gui-pango--paint-curly-bitmap
   r x y width height frame nelisp-gui-pango--right-curly-bitmap))

(defun nelisp-gui-pango--paint-left-curly (r x y width height frame)
  "Paint GNU's centered left continuation bitmap at X,Y."
  (nelisp-gui-pango--paint-curly-bitmap
   r x y width height frame nelisp-gui-pango--left-curly-bitmap))

(defun nelisp-gui-pango--paint-right-truncation (r x y width height frame)
  "Paint GNU's centered right truncation bitmap at X,Y."
  (nelisp-gui-pango--paint-curly-bitmap
   r x y width height frame nelisp-gui-pango--right-truncation-bitmap))

(defun nelisp-gui-pango--paint-left-truncation (r x y width height frame)
  "Paint GNU's centered left truncation bitmap at X,Y."
  (nelisp-gui-pango--paint-curly-bitmap
   r x y width height frame nelisp-gui-pango--left-truncation-bitmap))

(defun nelisp-gui-pango--families (r &optional layout)
  "Record actual Pango font runs, including fallback, for diagnostics."
  (let ((it (nelisp-gui-xcb-fast-call "pango_layout_get_iter" [:pointer :pointer] (or layout (aref r 2)))) (go t))
    (unwind-protect
        (while go
          (let ((run (nelisp-gui-xcb-fast-call "pango_layout_iter_get_run_readonly" [:pointer :pointer] it)))
            (when (> run 0)
              ;; Public x86-64 PangoGlyphItem.item -> PangoItem.analysis.font.
              (let* ((item (ptr-read-u64 run 0)) (font (ptr-read-u64 item 32))
                     (desc (nelisp-gui-xcb-fast-call "pango_font_describe" [:pointer :pointer] font)))
                (unwind-protect
                    (let ((family (nl-ffi-get-string
                                   (nelisp-gui-xcb-fast-call "pango_font_description_get_family" [:pointer :pointer] desc))))
                      (unless (member family (aref r 4)) (aset r 4 (cons family (aref r 4)))))
                  (nelisp-gui-xcb-fast-call "pango_font_description_free" [:void :pointer] desc)))))
          (setq go (= 1 (nelisp-gui-xcb-fast-call "pango_layout_iter_next_run" [:sint32 :pointer] it))))
      (nelisp-gui-xcb-fast-call "pango_layout_iter_free" [:void :pointer] it))))

(defun nelisp-gui-pango--font (r face &optional font-family font-size)
  "Return a reusable style font or a sized description for this run."
  (let* ((bold (cdr (assq :bold face))) (italic (cdr (assq :italic face)))
         (index (+ (if bold 1 0) (if italic 2 0)))
         (custom (or font-family
                     (and font-size (/= font-size
                                        (round nelisp-gui-pango--realized-font-size)))))
         (cache (aref r 11)) (desc (aref cache index)))
    (if (not custom)
        (or desc
            (let ((styled (nelisp-gui-xcb-call "pango_font_description_copy"
                                               [:pointer :pointer] (aref r 3))))
              (nelisp-gui-xcb-call "pango_font_description_set_weight" [:void :pointer :sint32]
                                   styled (if bold 700 nelisp-gui-pango--font-weight))
              (nelisp-gui-xcb-call "pango_font_description_set_style" [:void :pointer :sint32]
                                   styled (if italic 2 nelisp-gui-pango--font-style))
              ;; This is a cached wrapper description realization, not a
              ;; claim that Pango opened or loaded a native font.
              (when (bound-and-true-p nemacs-main--startup-trace-on)
                (setq nelisp-gui-pango--startup-font-realizations
                      (1+ nelisp-gui-pango--startup-font-realizations)))
              (aset cache index styled) styled))
      (let ((sized (nelisp-gui-xcb-call "pango_font_description_copy"
                                        [:pointer :pointer] (or desc (aref r 3)))))
        (when font-family
          (nelisp-gui-pango--set-description-family sized font-family))
        (nelisp-gui-xcb-call "pango_font_description_set_weight" [:void :pointer :sint32]
                             sized (if bold 700 nelisp-gui-pango--font-weight))
        (nelisp-gui-xcb-call "pango_font_description_set_style" [:void :pointer :sint32]
                             sized (if italic 2 nelisp-gui-pango--font-style))
        (when font-size
          (nelisp-gui-xcb-call "pango_font_description_set_absolute_size" [:void :pointer :double]
                               sized (* 1024.0 font-size)))
        sized))))

(defun nelisp-gui-pango--layout-cache-state (r)
  "Return R's separate single- and multi-paragraph layout caches."
  (let ((state (and (> (length r) 14) (aref r 14))))
    (cond
     ((and (vectorp state) (>= (length state) 4)) state)
     ((and (vectorp state) (= (length state) 2))
      (setq state (vector (aref state 0) (aref state 1)
                          (make-hash-table :test #'equal) 0))
      (aset r 14 state)
      state)
     (t
      (setq state (vector (make-hash-table :test #'equal) 0
                          (make-hash-table :test #'equal) 0))
      (when (> (length r) 14) (aset r 14 state))
      state))))

(defun nelisp-gui-pango--layout-cache-evict-oldest (table)
  "Unref and remove the least recently used layout in TABLE for R."
  (let (old-key old-entry)
    (maphash (lambda (key entry)
               (when (or (null old-entry) (< (aref entry 5) (aref old-entry 5)))
                 (setq old-key key old-entry entry)))
             table)
    (when old-entry
      (nelisp-gui-xcb-fast-call "g_object_unref" [:void :pointer] (aref old-entry 1))
      (remhash old-key table))))

(defun nelisp-gui-pango--layout (r text face x row &optional font-family pixel-advance font-size)
  "Return a content-keyed Pango layout, independent of its paint origin."
  (ignore x row)
  (let* ((state (nelisp-gui-pango--layout-cache-state r))
         (multiline (string-match-p "\n" text))
         (table-index (if multiline 2 0))
         (clock-index (if multiline 3 1))
         (table (aref state table-index))
         ;; Fontset rules are immutable values replaced when a frame changes.
         ;; Including them in the key avoids walking characters on cache hits.
         (rules (and (not font-family)
                     (nelisp-gui-pango--cached-frame-fontset-rules
                      (or nelisp-gui-pango--painting-frame
                          (selected-frame)))))
         ;; The Pango description reads weight and slant. Cairo applies
         ;; colors and other paint attributes after shaping.
         (key (list text (and (assq :bold face) (cdr (assq :bold face)))
                    (and (assq :italic face) (cdr (assq :italic face)))
                    nelisp-gui-pango-font nelisp-gui-pango--realized-font-size
                    nelisp-gui-pango-dpi rules pixel-advance font-family font-size))
         (entry (gethash key table)))
    (when (and (bound-and-true-p nemacs-main--startup-trace-on) rules
               (not (member rules nelisp-gui-pango--startup-fontset-rules)))
      ;; Count unique active rule values observed by this wrapper during the
      ;; paint; this is not a count of native fontset opens.
      (push rules nelisp-gui-pango--startup-fontset-rules))
    (if entry
        (progn
          (aset state clock-index (1+ (aref state clock-index)))
          (aset entry 5 (aref state clock-index))
          entry)
      (when (and (<= nelisp-gui-pango-maximum-layouts 0))
        (error "Pango layout capacity must be positive"))
      (when nelisp-gui-pango--trace-paint-start
        (setq nelisp-gui-pango--trace-runs-shaped
              (1+ nelisp-gui-pango--trace-runs-shaped)))
      (let* ((family-runs
              (nelisp-gui-pango--font-family-runs text font-family rules t))
             (layout (nelisp-gui-xcb-fast-call "pango_layout_copy" [:pointer :pointer]
                                          (aref r 2)))
             (complete nil))
        (unwind-protect
            (progn
              (let* ((description (nelisp-gui-pango--font r face font-family font-size))
                     (temporary (or font-family
                                    (and font-size (/= font-size
                                                      (round nelisp-gui-pango--realized-font-size))))))
                (unwind-protect
                    (nelisp-gui-xcb-call "pango_layout_set_font_description"
                                         [:void :pointer :pointer] layout description)
                  (when temporary
                    (nelisp-gui-xcb-fast-call "pango_font_description_free"
                                         [:void :pointer] description))))
              ;; A copied template is single-paragraph.  Newline-separated
              ;; gutter blocks need Pango paragraph layout, and live in the
              ;; dedicated multiline cache above.
              (when multiline
                (nelisp-gui-xcb-call "pango_layout_set_single_paragraph_mode"
                                     [:void :pointer :sint32] layout 0))
              (nelisp-gui-pango--text layout text r)
              (nelisp-gui-pango--set-font-family-runs layout family-runs)
              (unless (= 0 (nelisp-gui-xcb-fast-call "pango_layout_get_unknown_glyphs_count"
                                                 [:sint32 :pointer] layout))
                (error "Pango: missing glyphs"))
              (when nelisp-gui-pango-diagnose-families
                (nelisp-gui-pango--families r layout))
              (let* ((metrics (nelisp-gui-pango--size layout r))
                     (entry (vector key layout
                                    (/ (nelisp-gui-xcb-fast-call "pango_layout_get_baseline"
                                                            [:sint32 :pointer] layout)
                                       1024.0)
                                    (car metrics)
                                    (or pixel-advance
                                        (* nelisp-gui-pango-cell-width
                                           (if (string-match "[^ -~]" text)
                                               (emacs-frame-pixels-string-columns
                                                text emacs-redisplay-default-tab-width)
                                             (length text))))
                                    (1+ (aref state clock-index))
                                    (cdr metrics))))
                (aset state clock-index (aref entry 5))
                (when (>= (hash-table-count table) nelisp-gui-pango-maximum-layouts)
                  (nelisp-gui-pango--layout-cache-evict-oldest table))
                (puthash key entry table)
                (setq complete t)
                entry))
          (unless complete
            (nelisp-gui-xcb-fast-call "g_object_unref" [:void :pointer] layout)))))))

(defun nelisp-gui-pango--clear-layouts (r)
  "Clear the obsolete origin list while retaining content-keyed layouts."
  (aset r 10 nil))

(defun nelisp-gui-pango--clear-content-layouts (r)
  "Release all native layouts retained for R and reset both LRU clocks."
  (let ((state (nelisp-gui-pango--layout-cache-state r)))
    (dolist (index '(0 2))
      (let ((table (aref state index)))
        (maphash (lambda (_key entry)
                   (nelisp-gui-xcb-fast-call "g_object_unref" [:void :pointer]
                                        (aref entry 1)))
                 table)
        (clrhash table)))
    (aset state 1 0)
    (aset state 3 0)))

(defvar nelisp-gui-pango--paint-colors nil
  "The current paint's configured default foreground and background.")

(defun nelisp-gui-pango-run (r text face col row cells
                              &optional pixel-offset pixel-advance font-family font-size)
  "Paint TEXT at the shared grid origin, clipped to the shared advance CELLS."
  (let* ((cr (aref r 1))
         (x (+ nelisp-gui-pango--row-inset (* col nelisp-gui-pango-cell-width)
               (or pixel-offset 0)))
         (y (+ (* row nelisp-gui-pango-line-height)
               nelisp-gui-pango--body-y-offset
               (or nelisp-gui-pango--row-y-offset 0)))
         (width (let ((cells-width
                       (or pixel-advance (* cells nelisp-gui-pango-cell-width))))
                  ;; The last run of a mode line reaches its right edge.
                  (if (and nelisp-gui-pango--box-span
                           (> (+ x cells-width nelisp-gui-pango-cell-width)
                              (cdr nelisp-gui-pango--box-span)))
                      (max cells-width (- (cdr nelisp-gui-pango--box-span) x))
                    cells-width)))
         (default-bg
          (or (cdr nelisp-gui-pango--paint-colors)
              (nelisp-gui-pango--configured-color
               'background-color nelisp-gui-pango-background
               nelisp-gui-pango--default-background)))
         (fg (nelisp-gui-pango--color
              (cdr (assq :foreground face))
              (or (car nelisp-gui-pango--paint-colors)
                  (nelisp-gui-pango--configured-color
                   'foreground-color nelisp-gui-pango-foreground
                   nelisp-gui-pango--default-foreground))))
         (bg (nelisp-gui-pango--color (cdr (assq :background face)) default-bg))
         (entry (nelisp-gui-pango--layout r text face x row font-family pixel-advance font-size))
         (row-height (or nelisp-gui-pango--current-row-height
                         nelisp-gui-pango-line-height))
         (frame (nelisp-gui-pango--current-frame))
         (child-frame-p
          (and (fboundp 'emacs-frame-p) (emacs-frame-p frame)
               (emacs-frame-frame-parameter frame 'parent-frame)))
         (layout (aref entry 1))
         (box (cdr (assq :box face)))
         (plain-default
          (and (null face) (null font-family) (null font-size)
               nelisp-gui-pango--row-cleared
               (equal bg default-bg)
               (= (aref entry 3) (aref entry 4)))))
    (progn
      (when (cdr (assq :reverse face)) (let ((temp fg)) (setq fg bg bg temp)))
      (unless plain-default
        (nelisp-gui-xcb-fast-call "cairo_save" [:void :pointer] cr)
        (nelisp-gui-pango--rect r x y width row-height)
        (nelisp-gui-xcb-fast-call "cairo_clip" [:void :pointer] cr))
      ;; The row painter already cleared this background.
      (unless (and nelisp-gui-pango--row-cleared
                   (equal bg default-bg))
        (nelisp-gui-pango--source r bg)
        (nelisp-gui-xcb-fast-call "cairo_paint" [:void :pointer] cr))
      (when box
        (nelisp-gui-pango--run-box r box fg bg x y width row-height)
        (nelisp-gui-xcb-fast-call "cairo_fill" [:void :pointer] cr))
      (nelisp-gui-pango--source r fg)
      ;; Baseline is aligned across fonts, rather than each fallback top edge.
      (let* ((baseline (aref entry 2))
             (natural (aref entry 3))
             (advance (aref entry 4)))
        (if plain-default
            (nelisp-gui-xcb-fast-call "cairo_move_to" [:void :pointer :double :double]
                                 cr (float x)
                                 (+ (float y) (- nelisp-gui-pango-baseline baseline)))
          ;; Fallback fonts can have another natural advance. Align the
          ;; shaped run to the shared logical cells instead of clipping it.
          (nelisp-gui-xcb-fast-call "cairo_translate" [:void :pointer :double :double]
                               cr (float x) (float y))
          (when (and (> natural 0) (> advance 0) (/= natural advance)
                     (not (and child-frame-p (null font-family))))
            (nelisp-gui-xcb-call "cairo_scale" [:void :pointer :double :double]
                                 cr (/ (float advance) natural) 1.0))
          (nelisp-gui-xcb-fast-call "cairo_move_to" [:void :pointer :double :double]
                               cr 0.0 (- nelisp-gui-pango-baseline baseline)))
      )
      (nelisp-gui-xcb-fast-call "pango_cairo_show_layout" [:void :pointer :pointer] cr layout)
      (when (cdr (assq :underline face))
        (nelisp-gui-pango--rect r 0 (+ nelisp-gui-pango-baseline 1) width 1)
        (nelisp-gui-xcb-fast-call "cairo_fill" [:void :pointer] cr))
      (unless plain-default
        (nelisp-gui-xcb-fast-call "cairo_restore" [:void :pointer] cr)))))

(defun nelisp-gui-pango--run-box (r box fg bg x y width height)
  "Add the lines of BOX around a run of R at X, Y of size WIDTH by HEIGHT.
FG and BG are the run's colors.  A button style shades the top and left
lines lighter and the others darker than the background, as xterm.c does;
a pressed button swaps them.  The last lines are left for the caller to fill."
  (let* ((line-width (and (listp box) (plist-get box :line-width)))
         (edge (if (numberp line-width) (max 1 (abs line-width)) 1))
         (style (and (listp box) (plist-get box :style)))
         (span nelisp-gui-pango--box-span)
         (left-p (or (null span) (<= x (car span))))
         (right-p (or (null span) (>= (+ x width) (cdr span))))
         (color (if style
                    (let ((named (plist-get box :color)))
                      (if named (nelisp-gui-pango--echo-box-color box fg) bg))
                  (nelisp-gui-pango--echo-box-color box fg)))
         (light color) (dark color))
    (when style
      (setq light (mapcar (lambda (c) (min 255 (/ (* c 6) 5))) color)
            dark (mapcar (lambda (c) (/ (* c 3) 5)) color))
      (when (eq style 'pressed-button)
        (setq color light light dark dark color)))
    (nelisp-gui-pango--source r light)
    (nelisp-gui-pango--rect r x y width edge)
    (when left-p (nelisp-gui-pango--rect r x y edge height))
    (when style
      (nelisp-gui-xcb-fast-call "cairo_fill" [:void :pointer] (aref r 1))
      (nelisp-gui-pango--source r dark))
    (nelisp-gui-pango--rect r x (+ y (max 0 (- height edge))) width edge)
    (when right-p
      (nelisp-gui-pango--rect r (+ x (max 0 (- width edge))) y edge height))))

(defun nelisp-gui-pango-glyph-text (glyph)
  (apply #'string (cons (emacs-redisplay-glyph-char glyph)
                        (emacs-redisplay-glyph-composition glyph))))

(defun nelisp-gui-pango--echo-box-color (box foreground)
  "Return Cairo RGB for echo-run BOX, using FOREGROUND when unspecified."
  (let* ((value (cond ((eq box t) nil)
                      ((listp box) (plist-get box :color))
                      (t box)))
         (name (cond ((stringp value) value)
                     ((symbolp value) (symbol-name value)))))
    (or (and name (nelisp-gui-pango--color-channels name))
        (and value (nelisp-gui-pango--color value nil))
        foreground)))

(defvar nelisp-gui-pango--row-paint-overlays nil
  "Paint-only overlay spans intersecting the current source row.")

(defun nelisp-gui-pango--paint-overlay-rows (old new matrix)
  "Mark only rows intersecting changed paint spans OLD and NEW."
  (unless (equal old new)
    (let* ((spans (cl-set-exclusive-or old new :test #'equal))
           (rows (emacs-redisplay-glyph-matrix-rows matrix))
           (dirty (emacs-redisplay-glyph-matrix-dirty-set matrix))
           (first (caar spans))
           (last (cadar spans))
           changed)
      (when spans
        (dolist (span (cdr spans))
          (setq first (min first (car span))
                last (max last (cadr span))))
        (dotimes (i (length rows))
          (let* ((row (aref rows i))
                 (start (emacs-redisplay-glyph-row-start-pos row)))
            (when (and start (< start last))
              (let ((end (emacs-redisplay-glyph-row-end-pos row)))
                (when (and end (> end first)
                           (cl-some (lambda (span)
                                      (and (< (car span) end) (> (cadr span) start)))
                                    spans))
                  (aset dirty i t)
                  (push i changed)
                  (emacs-redisplay--set-line-number-row-dirty row nil)))))))
      changed)))

(defun nelisp-gui-pango--paint-spans (buffer start end)
  "Return GUI-only paint overlays for the displayed BUFFER range."
  (when (and (emacs-redisplay--standard-buffer-p buffer)
             (integerp start) (integerp end))
    (cdr (emacs-redisplay--split-xcb-overlays start (1+ end) buffer))))

(defun nelisp-gui-pango--row-paint-spans (row spans)
  "Select paint SPANS that reach a source position in ROW."
  (when spans
    (let ((start (emacs-redisplay-glyph-row-start-pos row))
          (end (emacs-redisplay-glyph-row-end-pos row)))
      (when (and start end)
        (cl-remove-if-not (lambda (span)
                            (and (< (car span) end) (> (cadr span) start)))
                          spans)))))

(defun nelisp-gui-pango--merge-paint-face (overlay face)
  "Apply realized OVERLAY attributes over FACE."
  (if (null face) overlay
    (append overlay (cl-remove-if (lambda (entry) (assq (car entry) overlay)) face))))

(defvar nelisp-gui-pango--region-background-cache nil
  "(TICK . RGB) for the active region background.")

(defun nelisp-gui-pango--region-background ()
  "Return the `region' face background as (rgb R G B), as GNU paints it."
  (let ((tick (and (boundp 'emacs-cc-xfaces-1-change-tick)
                   emacs-cc-xfaces-1-change-tick)))
    (if (and tick (eql (car nelisp-gui-pango--region-background-cache) tick))
        (cdr nelisp-gui-pango--region-background-cache)
      (let* ((rgb (nelisp-gui-pango--face-color 'region :background (selected-frame)))
             (value (cons 'rgb (or rgb '(64 80 100)))))
        (setq nelisp-gui-pango--region-background-cache (cons tick value))
        value))))

(defun nelisp-gui-pango-glyph-face (glyph)
  "Choose painting colors from shared face and shared active region state."
  (let* ((face (and glyph (emacs-redisplay-glyph-realized-face glyph)))
         (pos (and glyph (emacs-redisplay-glyph-buf-pos glyph)
                   (+ nelisp-gui-pango--row-pos-delta (emacs-redisplay-glyph-buf-pos glyph))))
         (region nelisp-gui-pango--region))
    (when (and pos nelisp-gui-pango--row-paint-overlays)
      (let ((span (cl-find-if (lambda (entry) (<= (car entry) pos (1- (cadr entry))))
                              nelisp-gui-pango--row-paint-overlays)))
        (when span
          (setq face (nelisp-gui-pango--merge-paint-face (nth 2 span) face)))))
    (if (and pos region (>= pos (car region)) (< pos (cdr region)))
        (cons (cons :background (nelisp-gui-pango--region-background))
              (assq-delete-all :background (copy-sequence face)))
      face)))

(defun nelisp-gui-pango--number-only-damage-p (row old full mode-or-header)
  "Whether ROW can be repainted by clearing only its number prefix."
  (and (not full) old (not mode-or-header)
       (emacs-redisplay-glyph-row-number-only-dirty-p row)
       (eq (emacs-redisplay-glyph-row-direction row) 'left-to-right)
       (> (emacs-redisplay-glyph-row-number-columns row) 0)
       (>= (length old) 8)
       (= (emacs-redisplay-glyph-row-number-columns row) (aref old 7))
       (= (emacs-redisplay-glyph-row-number-body-hash row) (aref old 6))))

(defun nelisp-gui-pango--row-needs-fringe-repaint-p
    (text-row mode-or-header number-only-damage)
  "Whether a row repaint must also restore its unchanged fringe pixels."
  (and text-row (not mode-or-header) (not number-only-damage)))

(defun nelisp-gui-pango--number-prefix-row (row)
  "Return a temporary glyph row containing only ROW's number prefix."
  (let* ((columns (min (emacs-redisplay-glyph-row-number-columns row)
                       (emacs-redisplay-glyph-row-used row)))
         (source (emacs-redisplay-glyph-row-glyphs row))
         (glyphs (make-vector columns nil)))
    (dotimes (i columns) (aset glyphs i (aref source i)))
    (emacs-redisplay--make-glyph-row
     :glyphs glyphs :used columns :hash (emacs-redisplay--row-hash glyphs columns)
     :direction 'left-to-right)))

(defun nelisp-gui-pango--number-prefix-field (row &optional cursor-context)
  "Return ROW's complete padded number text and realized face."
  (let* ((cursor-context (or cursor-context
                             nelisp-gui-pango--number-label-context))
         (columns (min (emacs-redisplay-glyph-row-number-columns row)
                       (emacs-redisplay-glyph-row-used row)))
         (state (and (fboundp 'emacs-redisplay--line-number-row-state)
                     (emacs-redisplay--line-number-row-state row)))
         (cached (and (fboundp 'emacs-redisplay-glyph-row-number-label-state)
                      (emacs-redisplay-glyph-row-number-label-state row)))
         (mode (and (vectorp cursor-context) (aref cursor-context 1)))
         (line (and state (aref state 3)))
         (point-line (and (vectorp cursor-context)
                          (aref cursor-context 2))))
    (if (and (vectorp cursor-context) (memq mode '(t relative))
             (integerp line) (integerp point-line)
             (integerp columns) (> columns 0))
        (let* ((signature
                (vector (aref cursor-context 0) mode line point-line
                        (aref cursor-context 3) (aref cursor-context 4)
                        (aref cursor-context 5) (aref cursor-context 6)
                        (aref cursor-context 7)
                        (emacs-redisplay-glyph-row-continuation-p row)
                        (and state (aref state 5))
                        emacs-redisplay--face-generation))
               (label
                (and (vectorp cached) (> (length cached) 4)
                     (equal signature (aref cached 4)) cached)))
          (unless label
            (let* ((label-face
                    (emacs-redisplay--line-number-label-and-face
                     (aref cursor-context 0) nil
                     (emacs-redisplay-glyph-row-continuation-p row)
                     nil nil point-line mode (aref cursor-context 3)
                     (aref cursor-context 4)
                     (aref cursor-context 5) (aref cursor-context 6)
                     (aref cursor-context 7) line
                     (and state (aref state 5)) t))
                   (text (concat (make-string
                                  (max 0 (- columns 1 (length (car label-face))))
                                  ?\s)
                                 (car label-face) " "))
                   (face (cdr label-face))
                   (face-data (emacs-redisplay--cursor-number-face-data face)))
              (setq label (vector text face (aref face-data 0)
                                  emacs-redisplay--face-generation signature))
              (when state (aset state 6 label))))
          (vector (aref label 0) (aref label 2)))
      (when (and (not cursor-context) (vectorp cached) (> (length cached) 4)
                 (fboundp 'emacs-redisplay--sync-cursor-number-row-glyphs))
        (emacs-redisplay--sync-cursor-number-row-glyphs row))
      (if (and (vectorp cached) (= (length cached) 4)
               (= (length (aref cached 0)) columns)
               (= (aref cached 3) emacs-redisplay--face-generation))
          (vector (aref cached 0) (aref cached 2))
      (let* ((glyphs (emacs-redisplay-glyph-row-glyphs row))
             (text (make-string columns ?\s))
             (face nil))
        (dotimes (i columns)
          (let ((glyph (aref glyphs i)))
            (when glyph
              (aset text i (emacs-redisplay-glyph-char glyph))
              (unless face
                (setq face (nelisp-gui-pango-glyph-face glyph))))))
          (vector text face))))))

(defun nelisp-gui-pango--row-cache-entry
    (key pos-delta hit-map row-start source-offset row number-field &optional number-mode)
  "Build a paint-cache entry, retaining gutter data only when numbered."
  (if number-mode
      (let ((columns (emacs-redisplay-glyph-row-number-columns row)))
        (if (> columns 0)
            (vector key nil pos-delta hit-map row-start source-offset
                    (emacs-redisplay-glyph-row-number-body-hash row)
                    columns
                    (and number-field (aref number-field 0))
                    (and number-field (aref number-field 1)))
          (vector key nil pos-delta hit-map row-start source-offset)))
    (vector key nil pos-delta hit-map row-start source-offset)))

(defun nelisp-gui-pango--number-prefix-text (row)
  "Return ROW's visible number as (TEXT START-COLUMN FACE), or nil."
  (let* ((field (nelisp-gui-pango--number-prefix-field row))
         (text (aref field 0))
         (start nil) (end nil))
    (dotimes (i (length text))
      (unless (= (aref text i) ?\s)
        (unless start (setq start i))
        (setq end i)))
    (when start
      (vector (substring text start (1+ end)) start (aref field 1)))))

(defun nelisp-gui-pango--number-cell-changes (old-field new-field)
  "Return changed prefix cells as (COLUMN CHAR FACE) triples."
  (let* ((old-text (and old-field (aref old-field 0)))
         (new-text (aref new-field 0))
         (old-face (and old-field (aref old-field 1)))
         (new-face (aref new-field 1))
         (face-changed (not (equal old-face new-face)))
         (limit (max (length (or old-text "")) (length new-text)))
         changes)
    (dotimes (i limit)
      (let ((old-char (if (and old-text (< i (length old-text)))
                          (aref old-text i) ?\s))
            (new-char (if (< i (length new-text)) (aref new-text i) ?\s)))
        (when (or (/= old-char new-char) face-changed)
          (push (list i new-char new-face) changes))))
    (nreverse changes)))

(defun nelisp-gui-pango--update-number-only-cache (row old number-field columns)
  "Refresh OLD's row key and retained number field for ROW."
  (let ((row-key (and (> (length old) 0) (aref old 0))))
    (when (and (consp row-key) (consp (cdr row-key)))
      (setcar (cdr row-key) (emacs-redisplay-glyph-row-hash row))))
  (when (> (length old) 6)
    (aset old 6 (emacs-redisplay-glyph-row-number-body-hash row)))
  (when (> (length old) 7)
    (aset old 7 columns))
  (when (> (length old) 8)
    (aset old 8 (aref number-field 0)))
  (when (> (length old) 9)
    (aset old 9 (aref number-field 1)))
  (emacs-redisplay--set-line-number-row-dirty row nil))

(defun nelisp-gui-pango--paint-number-only-damage
    (renderer row old number-field columns text-left text-right edges row-index
              y height row-y-offset row-inset &optional cache-only cursor-only-batch)
  "Paint changed number cells for ROW and refresh its retained cache entry."
  (let* ((old-text (and (> (length old) 8) (aref old 8)))
         (old-face (and (> (length old) 9) (aref old 9)))
         (changes
          (nelisp-gui-pango--number-cell-changes
           (and (stringp old-text) (vector old-text old-face))
           number-field))
         (background
          (nelisp-gui-pango--configured-color
           'background-color nelisp-gui-pango-background
           nelisp-gui-pango--default-background))
         (paint-start (and nelisp-gui-pango--trace-fields (float-time)))
         (batch-painted nil)
         (nelisp-gui-pango-baseline (nelisp-gui-pango--row-baseline row))
         (nelisp-gui-pango--row-y-offset row-y-offset)
         (nelisp-gui-pango--current-row-height height)
         (nelisp-gui-pango--row-inset row-inset)
         (nelisp-gui-pango--row-cleared t))
    (ignore text-right)
    (unless cache-only
      (setq batch-painted
            (and cursor-only-batch changes (vectorp renderer)
                 (> (length renderer) 14)
                 (nelisp-gui-pango--paint-number-only-damage-batch
                  renderer
                  (list (list row-index row old number-field columns y height
                              row-y-offset))
                  text-left height)))
      (unless batch-painted
        (dolist (change changes)
          (let* ((column (nth 0 change))
                 (char (nth 1 change))
                 (face (nth 2 change)))
            ;; Restore just this cell, then draw its cached single-character
            ;; layout. The digit layouts are warmed during the full paint.
            (nelisp-gui-pango--source renderer background)
            (nelisp-gui-pango--rect
             renderer (+ text-left (* column nelisp-gui-pango-cell-width))
             y nelisp-gui-pango-cell-width height)
            (nelisp-gui-xcb-fast-call "cairo_fill" [:void :pointer] (aref renderer 1))
            (nelisp-gui-pango-run renderer (char-to-string char) face
                                  (+ (nth 0 edges) column)
                                  (+ (nth 1 edges) row-index) 1)))))
    (unless batch-painted
      (nelisp-gui-pango--trace-add-ms 25 paint-start))
    (unless batch-painted
      (nelisp-gui-pango--update-number-only-cache
       row old number-field columns))
    nil))

(defun nelisp-gui-pango--paint-number-only-damage-batch
    (renderer entries text-left row-pixel-height)
  "Paint the changed cells in ENTRIES with cached glyph layouts.
Batch Cairo state and clears while keeping every clip to changed cells.
Return non-nil when the rows have uniform geometry suitable for this path."
  (let* ((columns (and entries (nth 4 (car entries))))
         (compatible
          (and entries (numberp row-pixel-height)
               (= row-pixel-height nelisp-gui-pango-line-height)
               (let ((safe t))
                 (dolist (entry entries)
                   (unless (and (= (nth 4 entry) columns)
                                (= (nth 6 entry) row-pixel-height)
                                (or (null (nth 7 entry))
                                    (zerop (nth 7 entry))))
                     (setq safe nil)))
                 safe))))
    (when compatible
      (let ((paint-start (and nelisp-gui-pango--trace-fields (float-time)))
            (faces nil)
            (cr (aref renderer 1)))
        ;; Keep only the distinct faces. The previous version materialized a
        ;; triple and a five-element cell list for every changed digit.
        (dolist (entry entries)
          (let* ((old (nth 2 entry))
                 (field (nth 3 entry))
                 (old-text (and (> (length old) 8)
                                (stringp (aref old 8)) (aref old 8)))
                 (old-face (and (> (length old) 9) (aref old 9)))
                 (new-text (aref field 0))
                 (face (aref field 1))
                 (face-changed (not (equal old-face face)))
                 (changed nil))
            (dotimes (column columns)
              (let ((before (if (and old-text (< column (length old-text)))
                                (aref old-text column) ?\s))
                    (after (if (< column (length new-text))
                               (aref new-text column) ?\s)))
                (when (or face-changed (/= before after))
                  (setq changed t))))
            (when (and changed (not (member face faces)))
              (push face faces))))
        (dolist (face faces)
          (let* ((fg (nelisp-gui-pango--color
                      (and (listp face) (cdr (assq :foreground face)))
                      (nelisp-gui-pango--configured-color
                       'foreground-color nelisp-gui-pango-foreground
                       nelisp-gui-pango--default-foreground)))
                 (bg (nelisp-gui-pango--color
                      (and (listp face) (cdr (assq :background face)))
                      (nelisp-gui-pango--configured-color
                       'background-color nelisp-gui-pango-background
                       nelisp-gui-pango--default-background)))
                 (reverse (and (listp face) (cdr (assq :reverse face))))
                 (underline (and (listp face) (cdr (assq :underline face))))
                 (layouts (make-hash-table :test #'eql)))
            (when reverse
              (let ((temp fg)) (setq fg bg bg temp)))
            (nelisp-gui-xcb-fast-call "cairo_save" [:void :pointer] cr)
            (nelisp-gui-xcb-fast-call "cairo_new_path" [:void :pointer] cr)
            ;; Build one clip containing exactly the cells whose character or
            ;; face changed for this group.
            (dolist (entry entries)
              (let* ((old (nth 2 entry))
                     (field (nth 3 entry))
                     (old-text (and (> (length old) 8)
                                    (stringp (aref old 8)) (aref old 8)))
                     (old-face (and (> (length old) 9) (aref old 9)))
                     (new-text (aref field 0))
                     (new-face (aref field 1))
                     (face-changed (not (equal old-face new-face))))
                (when (equal face new-face)
                  (dotimes (column columns)
                    (let ((before (if (and old-text (< column (length old-text)))
                                      (aref old-text column) ?\s))
                          (after (if (< column (length new-text))
                                     (aref new-text column) ?\s)))
                      (when (or face-changed (/= before after))
                        ;; The FFI table has no four-double cairo_rectangle;
                        ;; build the same closed path with scalar calls.
                        (nelisp-gui-pango--rect
                         renderer
                         (+ text-left (* column nelisp-gui-pango-cell-width))
                         (nth 5 entry)
                         nelisp-gui-pango-cell-width
                         (nth 6 entry))))))))
            (nelisp-gui-xcb-fast-call "cairo_clip" [:void :pointer] cr)
            (nelisp-gui-pango--source renderer bg)
            (nelisp-gui-xcb-fast-call "cairo_paint" [:void :pointer] cr)
            (nelisp-gui-pango--source renderer fg)
            ;; Draw changed glyphs directly from the warmed per-face cache.
            (dolist (entry entries)
              (let* ((old (nth 2 entry))
                     (field (nth 3 entry))
                     (old-text (and (> (length old) 8)
                                    (stringp (aref old 8)) (aref old 8)))
                     (old-face (and (> (length old) 9) (aref old 9)))
                     (new-text (aref field 0))
                     (new-face (aref field 1))
                     (face-changed (not (equal old-face new-face)))
                     (x (+ text-left 0))
                     (y (nth 5 entry)))
                (when (equal face new-face)
                  (dotimes (column columns)
                    (let ((before (if (and old-text (< column (length old-text)))
                                      (aref old-text column) ?\s))
                          (char (if (< column (length new-text))
                                    (aref new-text column) ?\s)))
                      (when (or face-changed (/= before char))
                        (let* ((cell-x (+ x (* column
                                              nelisp-gui-pango-cell-width)))
                               (layout-entry
                                (or (gethash char layouts)
                                    (let ((value
                                           (nelisp-gui-pango--layout
                                            renderer (char-to-string char) face
                                            cell-x y)))
                                      (puthash char value layouts)
                                      value)))
                               (natural (aref layout-entry 3))
                               (advance (aref layout-entry 4)))
                          (if (and (> natural 0) (> advance 0)
                                   (/= natural advance))
                              (progn
                                (nelisp-gui-xcb-fast-call "cairo_save"
                                                     [:void :pointer] cr)
                                (nelisp-gui-xcb-fast-call
                                 "cairo_translate"
                                 [:void :pointer :double :double]
                                 cr (float cell-x) (float y))
                                (nelisp-gui-xcb-fast-call
                                 "cairo_scale"
                                 [:void :pointer :double :double]
                                 cr (/ (float advance) natural) 1.0)
                                (nelisp-gui-xcb-fast-call
                                 "cairo_move_to"
                                 [:void :pointer :double :double] cr 0.0
                                 (- nelisp-gui-pango-baseline
                                    (aref layout-entry 2)))
                                (nelisp-gui-xcb-fast-call
                                 "pango_cairo_show_layout"
                                 [:void :pointer :pointer] cr
                                 (aref layout-entry 1))
                                (nelisp-gui-xcb-fast-call "cairo_restore"
                                                     [:void :pointer] cr))
                            (nelisp-gui-xcb-fast-call
                             "cairo_move_to"
                             [:void :pointer :double :double] cr
                             (float cell-x)
                             (+ (float y)
                                (- nelisp-gui-pango-baseline
                                   (aref layout-entry 2))))
                            (nelisp-gui-xcb-fast-call
                             "pango_cairo_show_layout"
                             [:void :pointer :pointer] cr
                             (aref layout-entry 1))))))))))
            (when underline
              (nelisp-gui-xcb-fast-call "cairo_new_path" [:void :pointer] cr)
              (dolist (entry entries)
                (let* ((old (nth 2 entry))
                       (field (nth 3 entry))
                       (old-text (and (> (length old) 8)
                                      (stringp (aref old 8)) (aref old 8)))
                       (old-face (and (> (length old) 9) (aref old 9)))
                       (new-text (aref field 0))
                       (new-face (aref field 1))
                       (face-changed (not (equal old-face new-face)))
                       (y (nth 5 entry)))
                  (when (equal face new-face)
                    (dotimes (column columns)
                      (let ((before
                             (if (and old-text (< column (length old-text)))
                                 (aref old-text column) ?\s))
                            (after (if (< column (length new-text))
                                       (aref new-text column) ?\s)))
                        (when (or face-changed (/= before after))
                          (nelisp-gui-pango--rect
                           renderer
                           (+ text-left (* column nelisp-gui-pango-cell-width))
                           (+ y nelisp-gui-pango-baseline 1)
                           nelisp-gui-pango-cell-width 1)))))))
              (nelisp-gui-xcb-fast-call "cairo_fill" [:void :pointer] cr))
            (nelisp-gui-xcb-fast-call "cairo_restore" [:void :pointer] cr)))
        (nelisp-gui-pango--trace-add-ms 25 paint-start)
        (dolist (entry entries)
          (nelisp-gui-pango--update-number-only-cache
           (nth 1 entry) (nth 2 entry) (nth 3 entry) (nth 4 entry)))
        t))))

(defun nelisp-gui-pango--cursor-number-only-rows-p (rows cache dirty height)
  "Whether every damaged row can be skipped or repainted through its gutter.
The caller separately proves the matrix changed only in point metadata."
  (let ((index 0) (safe t))
    (while (and safe (< index height))
      (when (and (or (vectorp dirty) (bool-vector-p dirty))
                 (< index (length dirty)) (aref dirty index))
        (let ((row (aref rows index))
              (old (and (< index (length cache)) (aref cache index))))
          (unless (or (and old
                           (zerop (emacs-redisplay-glyph-row-number-columns row)))
                      (nelisp-gui-pango--number-only-damage-p row old nil nil))
            (setq safe nil))))
      (setq index (1+ index)))
    safe))

(defun nelisp-gui-pango--cursor-number-block-plan (rows)
  "Return a multiline paint plan for contiguous numbered ROWS.
Each row entry is (INDEX TEXT FACE COLUMNS HEIGHT Y-OFFSET)."
  (when rows
    (let* ((first (nth 0 (car rows)))
           (columns (nth 3 (car rows)))
           (height (nth 4 (car rows)))
           (index first)
           (valid (and (integerp columns) (> columns 0)
                       (integerp height) (> height 0)))
           faces)
      (dolist (row rows)
        (unless (and valid (= (nth 0 row) index)
                     (equal (nth 3 row) columns)
                     (equal (nth 4 row) height)
                     (or (null (nth 5 row)) (zerop (nth 5 row)))
                     (stringp (nth 1 row)))
          (setq valid nil))
        (setq index (1+ index))
        (unless (assoc (nth 2 row) faces)
          (push (cons (nth 2 row) t) faces)))
      ;; Distinct line-number faces need separate layouts.  More face groups
      ;; are still correct with padded blank rows, but the simple batch would
      ;; cost more than the row painter.
      (when (and valid (<= (length faces) 2))
        (let* ((count (length rows))
               (blank (make-string columns ?\s))
               (runs
                (mapcar
                 (lambda (entry)
                   (let ((face (car entry)))
                     (cons face
                           (mapconcat
                            (lambda (row)
                              (if (equal face (nth 2 row))
                                  (nth 1 row) blank))
                            rows "\n"))))
                 (nreverse faces))))
          (list first count columns height runs))))))

(defun nelisp-gui-pango--paint-cursor-number-block
    (renderer plan edges text-left body-top row-inset)
  "Paint PLAN as one multiline layout per line-number face when row pitches fit."
  (let* ((first (nth 0 plan))
         (count (nth 1 plan))
         (columns (nth 2 plan))
         (row-pixel-height (nth 3 plan))
         (height (* count row-pixel-height))
         (top (+ body-top (* first row-pixel-height)))
         (width (* columns nelisp-gui-pango-cell-width))
         (nelisp-gui-pango--row-y-offset 0)
         (nelisp-gui-pango--current-row-height height)
         (nelisp-gui-pango--row-inset row-inset)
         (nelisp-gui-pango--row-cleared t)
         (row (+ (nth 1 edges) first))
         (layouts-fit-p
          (cl-every
           (lambda (run)
             (let* ((entry (nelisp-gui-pango--layout
                            renderer (cdr run) (car run) (nth 0 edges) row))
                    (layout-height (and (> (length entry) 6) (aref entry 6))))
               (and (numberp layout-height) (= layout-height height))))
           (nth 4 plan))))
    (when layouts-fit-p
      (nelisp-gui-pango--source renderer nelisp-gui-pango-background)
      (nelisp-gui-pango--rect renderer text-left top width height)
      (nelisp-gui-xcb-fast-call "cairo_fill" [:void :pointer] (aref renderer 1))
      (dolist (run (nth 4 plan))
        (nelisp-gui-pango-run renderer (cdr run) (car run)
                              (nth 0 edges) row columns))
      t)))

(defun nelisp-gui-pango--cursor-cell-for-point
    (matrix point &optional buffer logical-cursor)
  "Return the visual cursor cell for POINT, putting empty source rows at column 0.
BUFFER lets numbered token rows distinguish an empty source line from a row
whose line-cache key is not the :source sentinel.  LOGICAL-CURSOR, when
non-nil, is the cell `emacs-redisplay--cursor-for-point' already returned for
POINT on MATRIX's current rows."
  (let* ((cursor
          (if (fboundp 'emacs-redisplay--visual-cursor-for-point)
              (emacs-redisplay--visual-cursor-for-point
               matrix point logical-cursor)
            (emacs-redisplay-glyph-matrix-cursor matrix)))
         (row-index (car-safe cursor))
         (rows (emacs-redisplay-glyph-matrix-rows matrix))
         (inputs (emacs-redisplay-glyph-matrix-line-cache matrix)))
    (if (and cursor (integerp row-index) (>= row-index 0)
             (< row-index (length rows))
             (vectorp inputs) (< row-index (length inputs))
             (let* ((row (aref rows row-index))
                    (row-input (aref inputs row-index))
                    (row-kind (car-safe row-input))
                    (start (emacs-redisplay-glyph-row-start-pos row))
                    (end (emacs-redisplay-glyph-row-end-pos row))
                    (candidate
                     (or (eq row-kind :source)
                         (and buffer
                              (not (memq row-kind '(:mode :tab :header)))
                              (integerp start) (integerp end)
                              (<= start point) (<= point end))))
                    (glyphs (emacs-redisplay-glyph-row-glyphs row))
                    ;; Scan from the end: synthetic gutter and indentation
                    ;; glyphs come first in a row.
                    (index (min (length glyphs)
                                (emacs-redisplay-glyph-row-used row)))
                    (has-source-glyph nil))
               (and candidate
                    (progn
                      (while (and (> index 0) (not has-source-glyph))
                        (setq index (1- index))
                        (let ((glyph (aref glyphs index)))
                          ;; A newline carries a source position but has no
                          ;; visible cell. Synthetic gutter glyphs also do not
                          ;; make an empty source row non-empty.
                          (when (and glyph
                                     (not (emacs-redisplay-glyph-synthetic glyph))
                                     (not (eq (emacs-redisplay-glyph-char glyph) ?\n))
                                     (emacs-redisplay--effective-buf-pos row glyph))
                            (setq has-source-glyph t))))
                      (not has-source-glyph))
                    ;; Few rows get here, so probe the buffer last.
                    (or (eq row-kind :source)
                        (and (emacs-redisplay--standard-buffer-p buffer)
                             (with-current-buffer buffer
                               (save-excursion
                                 (goto-char point)
                                 (= (line-beginning-position)
                                    (line-end-position)))))))))
        (cons row-index
              (or (emacs-redisplay-glyph-row-number-columns
                   (aref rows row-index))
                  0))
      cursor)))
(defun nelisp-gui-pango--paint-cursor-cell
    (renderer row row-index column edges text-left text-right body-top
              row-pixel-height row-offset row-inset region)
  "Restore one underlying text cell before drawing the new cursor."
  (let* ((glyphs (emacs-redisplay-glyph-row-glyphs row))
         (used (emacs-redisplay-glyph-row-used row))
         (cursor-glyph (and (integerp column) (<= 0 column) (< column used)
                            (< column (length glyphs)) (aref glyphs column)))
         (cursor-char (and cursor-glyph
                           (emacs-redisplay-glyph-char cursor-glyph)))
         (cjk-cursor
          (and (integerp cursor-char) (>= cursor-char #x2e80)
               (emacs-redisplay--cjk-character-p cursor-char)))
         (offset (if (fboundp 'emacs-redisplay-glyph-row-pixel-offset)
                     (emacs-redisplay-glyph-row-pixel-offset
                      row column nelisp-gui-pango-cell-width)
                   (* column nelisp-gui-pango-cell-width)))
         (x (+ text-left offset))
         (height (or (emacs-redisplay-glyph-row-pixel-height row)
                     row-pixel-height))
         (y (+ body-top (* row-index row-pixel-height) (or row-offset 0)))
         (mode (or (car-safe nelisp-gui-pango--cursor-restore-shape) 'bar))
         (thickness (max 1 (or (cadr nelisp-gui-pango--cursor-restore-shape) 2)))
         (restore-x x)
         (restore-y y)
         (restore-width (if (or cjk-cursor
                                (and cursor-glyph
                                     (eq (car-safe
                                          (emacs-redisplay-glyph-display-spec
                                           cursor-glyph))
                                         'image)))
                            (or (emacs-redisplay-glyph-pixel-advance cursor-glyph)
                                nelisp-gui-pango-cell-width)
                          nelisp-gui-pango-cell-width))
         (restore-height height)
         (cr (aref renderer 1))
         (background
          (or (and (>= x text-right)
                   (fboundp 'nelisp-gui-pango--fringe-background)
                   (nelisp-gui-pango--fringe-background
                    (and (fboundp 'emacs-frame-selected-frame)
                         (nelisp-gui-pango--current-frame))))
              (nelisp-gui-pango--configured-color
               'background-color nelisp-gui-pango-background
               nelisp-gui-pango--default-background)))
         (nelisp-gui-pango--row-inset row-inset)
         (nelisp-gui-pango--row-y-offset row-offset)
         (nelisp-gui-pango--current-row-height height)
         (nelisp-gui-pango--row-cleared t)
         (nelisp-gui-pango--row-pos-delta
          (emacs-redisplay-glyph-row-pos-delta row))
         (nelisp-gui-pango--region region))
    (pcase mode
      ('bar
       (setq restore-width (min restore-width thickness)))
      ('hbar
       (setq restore-y (+ y (max 0 (- height thickness)))
             restore-height (min height thickness))))
    (when (and (integerp column) (<= 0 column) (<= x text-right))
      ;; Bar cursors paint only a stripe; box-like cursors may leave ink on any
      ;; cell edge, so those restore the complete cell.
      (nelisp-gui-xcb-fast-call "cairo_save" [:void :pointer] cr)
      (nelisp-gui-xcb-fast-call "cairo_new_path" [:void :pointer] cr)
      (nelisp-gui-pango--rect
       renderer restore-x restore-y restore-width restore-height)
      (nelisp-gui-xcb-fast-call "cairo_clip" [:void :pointer] cr)
      (nelisp-gui-pango--source renderer background)
      (nelisp-gui-xcb-fast-call "cairo_paint" [:void :pointer] cr)
      ;; A neighbouring glyph can overhang into this stripe.  Redraw the row
      ;; through the same painter as a full update so that ink on either
      ;; side of the cell boundary is restored under the clip; runs away
      ;; from the cell and its two neighbours cannot reach the clip.
      (let ((nelisp-gui-pango--row-paint-pixels
             (cons (- offset nelisp-gui-pango-cell-width)
                   (+ offset restore-width nelisp-gui-pango-cell-width))))
        (nelisp-gui-pango-row
         renderer row (nth 0 edges) (+ (nth 1 edges) row-index)
         (min (length glyphs) used)))
      (nelisp-gui-xcb-fast-call "cairo_restore" [:void :pointer] cr))))

(defvar emacs-frame-input-focused)

(defun nelisp-gui-pango--cursor-shape (frame buffer)
  "Return normalized cursor drawing mode and thickness for FRAME, BUFFER."
  (let* ((type (if (fboundp 'emacs-redisplay--cursor-type)
                   (emacs-redisplay--cursor-type buffer)
                 'box))
         ;; Focus that only `select-frame' recorded is not the window
         ;; system's: GNU draws a hollow box until the frame gets it.
         (focused (and (bound-and-true-p emacs-frame-input-focused)
                       (if (fboundp 'emacs-frame-frame-focus)
                           (emacs-frame-frame-focus frame)
                         t))))
    (when (eq type t)
      (setq type (or (and (fboundp 'emacs-frame-frame-parameter)
                          (emacs-frame-frame-parameter frame 'cursor-type))
                     ;; A shared frame record already answered above.
                     (and (fboundp 'frame-parameter)
                          (not (and (fboundp 'emacs-frame-p) (emacs-frame-p frame)))
                          (ignore-errors (frame-parameter frame 'cursor-type)))
                     'box)))
    (when (and (eq type 'box) (not focused))
      (setq type 'hollow))
    (cond
     ((null type) '(none 0))
     ((eq type 'hollow) '(hollow 1))
     ((eq type 'box) '(box 0))
     ((eq type 'bar)
      (list 'bar 2))
     ((and (consp type) (eq (car type) 'bar))
      (list 'bar (max 1 (or (cdr type) 2))))
     ((eq type 'hbar) '(hbar 2))
     ((and (consp type) (eq (car type) 'hbar))
      (list 'hbar (max 1 (or (cdr type) 2))))
     (t '(box 0)))))

(defvar nelisp-gui-pango--ghost-cursors (make-hash-table :test 'eq :weakness 'key)
  "Cursor last painted in each window that is not selected, as (ROW COL SHAPE).")

(defun nelisp-gui-pango--ghost-cursor-shape (frame buffer)
  "Return the drawing mode of BUFFER's cursor in a non-selected window of FRAME.
As in xdisp.c `get_window_cursor_type': with
`cursor-in-non-selected-windows' t, a box turns hollow and a bar loses
one pixel; any other value is the cursor type to use."
  (let ((other (buffer-local-value 'cursor-in-non-selected-windows buffer))
        (shape (nelisp-gui-pango--cursor-shape frame buffer)))
    (cond
     ((or (null other) (eq (car shape) 'none)) '(none 0))
     ((eq other t)
      (cond ((eq (car shape) 'box) '(hollow 1))
            ((and (memq (car shape) '(bar hbar)) (> (cadr shape) 1))
             (list (car shape) (1- (cadr shape))))
            (t shape)))
     ((memq other '(box hollow)) (list other (if (eq other 'box) 0 1)))
     ((memq other '(bar hbar)) (list other 2))
     ((memq (car-safe other) '(bar hbar))
      (list (car other) (max 1 (or (cdr other) 2))))
     (t '(box 0)))))

(defun nelisp-gui-pango--ghost-cursor (w selected matrix frame buffer cache dirty)
  "Return the cursor to paint in window W when it is not SELECTED, or nil.
The result has the form of the selected window's cursor state.  When the
cursor painted earlier moved or left, damage its row of MATRIX in CACHE
and DIRTY so that the row is painted again."
  (let* ((old (gethash w nelisp-gui-pango--ghost-cursors))
         (cursor (and (not (eq w selected))
                      (nelisp-gui-pango--cursor-cell-for-point
                       matrix (emacs-window-window-point w) buffer)))
         (shape (and cursor (nelisp-gui-pango--ghost-cursor-shape frame buffer)))
         (new (and shape (not (eq (car shape) 'none))
                   (list (car cursor) (cdr cursor) shape))))
    (when (and old (not (equal old new)) (< (car old) (length cache)))
      (aset cache (car old) nil)
      (when dirty (aset dirty (car old) t)))
    (if new
        (puthash w new nelisp-gui-pango--ghost-cursors)
      (when old (remhash w nelisp-gui-pango--ghost-cursors)))
    (and new (list w (car cursor) cursor matrix shape))))

(defun nelisp-gui-pango--restore-old-cursor-cell
    (renderer rows height cursor old-cursor edges text-left text-right body-top
              row-pixel-height row-offsets row-inset region
              &optional force old-shape)
  "Restore the previous cursor cell when a cursor-only update moves it."
  (when (and (consp old-cursor)
             (integerp (car old-cursor)) (<= 0 (car old-cursor))
             (< (car old-cursor) height)
             (integerp (cdr old-cursor))
             (or force (null cursor)
                 (not (and (consp cursor)
                           (integerp (car cursor))
                           (integerp (cdr cursor))
                           (= (car old-cursor) (car cursor))
                           (= (cdr old-cursor) (cdr cursor))))))
    (let* ((row-index (car old-cursor))
           (row (aref rows row-index))
           (column (cdr old-cursor))
           (offset (and row-offsets (aref row-offsets row-index))))
      (when (and (<= 0 column)
                 (<= column (emacs-redisplay-glyph-row-used row)))
        (let ((nelisp-gui-pango--cursor-restore-shape old-shape))
          (nelisp-gui-pango--paint-cursor-cell
           renderer row row-index column edges text-left text-right body-top
           row-pixel-height offset row-inset region))))))

(defun nelisp-gui-pango--paint-cursor-only-row-number-damage
    (renderer row old number-field columns text-left text-right edges row-index
              y height row-y-offset row-inset rows matrix-height cursor
              old-cursor body-top row-pixel-height row-offsets region
              &optional shape-changed old-shape)
  "Paint number damage for ROW, restoring its moved cursor stripe first."
  (when (and (integerp row-index)
             (consp old-cursor)
             (integerp (car old-cursor))
             (integerp (cdr old-cursor))
             (= row-index (car old-cursor))
             (not (and (consp cursor)
                       (integerp (car cursor))
                       (integerp (cdr cursor))
                       (= (car old-cursor) (car cursor))
                       (= (cdr old-cursor) (cdr cursor))
                       (not shape-changed))))
    (nelisp-gui-pango--restore-old-cursor-cell
     renderer rows matrix-height cursor old-cursor edges text-left text-right
     body-top row-pixel-height row-offsets row-inset region shape-changed
     old-shape))
  (nelisp-gui-pango--paint-number-only-damage
   renderer row old number-field columns text-left text-right edges row-index
   y height row-y-offset row-inset nil t))

(defun nelisp-gui-pango--paint-cursor-number-only-rows
    (renderer rows cache dirty height cursor edges text-left text-right
              body-top row-pixel-height row-offsets _header-height text-bottom
              row-inset &optional old-cursor region iteration-guard
              shape-changed old-shape)
  "Paint and cache the numbered rows in a proven cursor-only update.
ITERATION-GUARD, when non-nil, is called once for each visited row."
  (let ((index 0) (number-rows nil) (cursor-redraw nil))
    (while (< index height)
      (when iteration-guard (funcall iteration-guard index))
      (let ((row (and (< index (length rows)) (aref rows index))))
        (when (and row
                   (not (emacs-redisplay-glyph-row-continuation-p row))
                   (or (vectorp dirty) (bool-vector-p dirty))
                   (< index (length dirty)) (aref dirty index)
                   (< index (length cache)))
          (let* ((old (aref cache index))
                 (columns (emacs-redisplay-glyph-row-number-columns row))
                 (number-field (nelisp-gui-pango--number-prefix-field row))
                 (row-y-offset (and row-offsets (aref row-offsets index)))
                 (row-height (or (emacs-redisplay-glyph-row-pixel-height row)
                                 row-pixel-height))
                 (y (+ body-top (* index row-pixel-height)
                       (or row-y-offset 0)))
                 (display-height
                  (if (not row-offsets) row-height
                    (max 0 (min row-height (- text-bottom y))))))
            (when (> columns 0)
              (push (list index row old number-field columns y display-height
                          row-y-offset)
                    number-rows)
              (when (and cursor (= index (car cursor)))
                (setq cursor-redraw t))))))
      (setq index (1+ index)))
    (setq number-rows (nreverse number-rows))
    (let* ((block-rows
            (mapcar (lambda (entry)
                      (list (nth 0 entry)
                            (aref (nth 3 entry) 0)
                            (aref (nth 3 entry) 1)
                            (nth 4 entry) (nth 6 entry) (nth 7 entry)))
                    number-rows))
           (block-plan (nelisp-gui-pango--cursor-number-block-plan block-rows))
           (block-result
            (and block-plan
                 (condition-case error-data
                     (if (nelisp-gui-pango--paint-cursor-number-block
                          renderer block-plan edges text-left body-top row-inset)
                         'painted
                       'layout-rejected)
                   (error
                    (list 'error
                          (if (string-match-p
                               "missing glyphs"
                               (condition-case nil
                                   (error-message-string error-data)
                                 (error "")))
                              'missing-glyphs
                            'block-layout-error))))))
           (block-painted (eq block-result 'painted)))
      (if block-painted
          (dolist (entry number-rows)
            (nelisp-gui-pango--update-number-only-cache
             (nth 1 entry) (nth 2 entry) (nth 3 entry) (nth 4 entry)))
        (when number-rows
          (nelisp-gui-pango--trace-cursor-number-fallback
           (cond ((eq block-result 'layout-rejected) 'block-layout-rejected)
                 ((consp block-result) (cadr block-result))
                 (t 'block-plan-unavailable))))
        (unless (nelisp-gui-pango--paint-number-only-damage-batch
                 renderer number-rows text-left row-pixel-height)
          (when number-rows
            (nelisp-gui-pango--trace-cursor-number-fallback
             'number-batch-rejected))
          (dolist (entry number-rows)
            (nelisp-gui-pango--paint-number-only-damage
             renderer (nth 1 entry) (nth 2 entry) (nth 3 entry) (nth 4 entry)
             text-left text-right edges (nth 0 entry) (nth 5 entry)
             (nth 6 entry) (nth 7 entry) row-inset nil t)))))
      (nelisp-gui-pango--restore-old-cursor-cell
       renderer rows height cursor old-cursor edges text-left text-right body-top
       row-pixel-height row-offsets row-inset region shape-changed old-shape)
    (cons (length number-rows) cursor-redraw)))

(defun nelisp-gui-pango--paint-number-prefix (renderer number left top)
  "Paint NUMBER's visible text without shaping its cleared padding cells."
  (when number
    (nelisp-gui-pango-run renderer (aref number 0) (aref number 2)
                          (+ left (aref number 1)) top
                          (length (aref number 0)))))

(defun nelisp-gui-pango--warm-number-cell-layouts (renderer number-field)
  "Warm the single-character layouts used by NUMBER-FIELD cursor updates."
  (let ((face (aref number-field 1)))
    (when face
      (dolist (char '(?0 ?1 ?2 ?3 ?4 ?5 ?6 ?7 ?8 ?9 ?- ?\s))
        (nelisp-gui-pango--layout
         renderer (char-to-string char) face 0 0)))))


(defun nelisp-gui-pango--ascii-row-overlay-faces (row source)
  "Map paint overlays to cells of a verified ASCII SOURCE row."
  (when (and nelisp-gui-pango--row-paint-overlays source
             (null nelisp-gui-pango--region)
             (zerop (emacs-redisplay-glyph-row-number-columns row))
             (eq (emacs-redisplay-glyph-row-direction row) 'left-to-right)
             (not (emacs-redisplay-glyph-row-continuation-p row))
             (not (emacs-redisplay-glyph-row-left-truncated-p row))
             (not (emacs-redisplay-glyph-row-right-truncated-p row)))
    (let* ((text (car source))
           (used (emacs-redisplay-glyph-row-used row))
           (start (emacs-redisplay-glyph-row-start-pos row)))
      (when (and start
                 (= used (- (length text) (if (string-suffix-p "\n" text) 1 0)))
                 (not (string-match-p "[^\n -~]" text)))
        (let ((faces (make-vector used nil)))
          ;; Paint spans are ordered from highest to lowest priority.
          (dolist (span (reverse nelisp-gui-pango--row-paint-overlays))
            (let ((column (max 0 (- (car span) start)))
                  (end (min used (- (cadr span) start))))
              (while (< column end)
                (aset faces column (nth 2 span))
                (setq column (1+ column)))))
          faces)))))

(defun nelisp-gui-pango--row-runs (glyph-row width)
  "Prepare origin-independent paint runs from GLYPH-ROW."
  (let* ((input nelisp-gui-pango--row-input)
         (source (and (eq (car-safe input) :source) (= (nth 2 input) 0) (nth 1 input)))
         (text (and source (null (nth 6 source)) (null (nth 7 source))
                    (null nelisp-gui-pango--region)
                    (null nelisp-gui-pango--row-paint-overlays) (car source)))
         (glyphs (emacs-redisplay-glyph-row-glyphs glyph-row))
         (used (emacs-redisplay-glyph-row-used glyph-row))
         (last (and (> used 0) (aref glyphs (1- used))))
         (content-width
          (if (and (eq (emacs-redisplay-glyph-row-direction glyph-row)
                       'left-to-right)
                   (nelisp-gui-pango--pixel-truncation-marker-p last))
              (1- width)
            width))
         (cell-width nelisp-gui-pango-cell-width)
         (overlay-faces (nelisp-gui-pango--ascii-row-overlay-faces glyph-row source))
         (decorated (and (not overlay-faces)
                         (or nelisp-gui-pango--region nelisp-gui-pango--row-paint-overlays)))
         (ascii-row (and text (= (length text) content-width)
                         (not (string-match "[^ -~]" text))))
         (metric-row nil)
         (i 0) (pixel-offset 0) (runs nil))
    ;; Build runs and test their metrics in the same walk.  Choosing between
    ;; pixel and cell coordinates needs the result for the entire row.
    (while (< i content-width)
      (let ((glyph (aref glyphs i)))
        (if (null glyph)
            (setq i (1+ i) pixel-offset (+ pixel-offset cell-width))
          (let* ((start i)
                 (face (cond (decorated (nelisp-gui-pango-glyph-face glyph))
                             ((and overlay-faces (aref overlay-faces i))
                              (nelisp-gui-pango--merge-paint-face
                               (aref overlay-faces i)
                               (emacs-redisplay--glyph-slot glyph realized-face)))
                             (t (emacs-redisplay--glyph-slot glyph realized-face))))
                 (family (emacs-redisplay--glyph-slot glyph pixel-family))
                 (size (emacs-redisplay--glyph-slot glyph pixel-size))
                 (composition (emacs-redisplay--glyph-slot glyph composition))
                 (display (emacs-redisplay--glyph-slot glyph display-spec))
                 (chars nil) (run-width 0)
                 (next glyph))
            (while next
              (let* ((span (max 1 (emacs-redisplay--glyph-slot next width)))
                     (advance (emacs-redisplay--glyph-slot next pixel-advance))
                     (cell-span (* span cell-width)))
                (when (or size display
                          (and advance
                               (or (/= advance cell-span)
                                   (and family
                                        (not (equal family nelisp-gui-pango-font))))))
                  (setq metric-row t))
                (push (emacs-redisplay--glyph-slot next char) chars)
                (setq run-width (+ run-width (or advance cell-span))
                      i (+ i span)))
              (setq next (and (null composition) (null display)
                              (< i content-width) (aref glyphs i)))
              (unless (and next (null (emacs-redisplay--glyph-slot next composition))
                           (null (emacs-redisplay--glyph-slot next display-spec))
                           (equal family (emacs-redisplay--glyph-slot next pixel-family))
                           (equal size (emacs-redisplay--glyph-slot next pixel-size))
                           (equal face
                                  (cond
                                   (decorated (nelisp-gui-pango-glyph-face next))
                                   ((and overlay-faces (aref overlay-faces i))
                                    (nelisp-gui-pango--merge-paint-face
                                     (aref overlay-faces i)
                                     (emacs-redisplay--glyph-slot next realized-face)))
                                   (t (emacs-redisplay--glyph-slot next realized-face)))))
                (setq next nil)))
            (dolist (char composition) (push char chars))
            (push (if (eq (car-safe display) 'image)
                      (list chars face start (- i start) pixel-offset run-width
                            family size display)
                    (list chars face start (- i start) pixel-offset run-width
                          family size))
                  runs)
            (setq pixel-offset (+ pixel-offset run-width))))))
    (if (and ascii-row (not metric-row))
        (when (> width 0) (list (list text nil 0 width 0 nil nil nil)))
      (mapcar (lambda (run)
                (setcar run (apply #'string (nreverse (car run))))
                (if metric-row (setcar (nthcdr 2 run) 0)
                  (setcar (nthcdr 4 run) 0))
                run)
              (nreverse runs)))))

(defvar nelisp-gui-pango--row-runs-cache (make-hash-table :test 'equal)
  "Bounded cache of paint instructions without native resources.")

(defvar nelisp-gui-pango--row-number-field nil
  "Padded number text and realized face for the row being painted.")

(defvar nelisp-gui-pango--row-paint-pixels nil
  "Nil, or (LO . HI): paint only runs whose ink box meets row pixels LO..HI.
Pixels count from the row's first text column.  Restoring the old cursor
cell binds it to the cell and one cell on either side, all that its clip
can show.")

(defun nelisp-gui-pango-row (r glyph-row left top width)
  "Paint the shared matrix row, reusing glyph grouping when its inputs match."
  (let* ((nelisp-gui-pango--text-ascent nelisp-gui-pango-baseline)
         (nelisp-gui-pango-baseline (nelisp-gui-pango--row-baseline glyph-row))
         (span (and (null (cdr nelisp-gui-pango--row-paint-overlays))
                    (car nelisp-gui-pango--row-paint-overlays)))
         (row-face (and span
                        (null nelisp-gui-pango--region)
                        (zerop (emacs-redisplay-glyph-row-number-columns glyph-row))
                        (<= (car span) (emacs-redisplay-glyph-row-start-pos glyph-row))
                        (>= (cadr span) (emacs-redisplay-glyph-row-end-pos glyph-row))
                        (nth 2 span)))
         ;; An overlay covering the whole text row can recolor existing runs.
         (nelisp-gui-pango--row-paint-overlays
          (unless row-face nelisp-gui-pango--row-paint-overlays))
         (input nelisp-gui-pango--row-input)
         ;; Matrix keys describe rendered glyphs independent of their current
         ;; row index.  Gutter labels and the region are separate paint inputs.
         (key (and input (not (memq (car-safe input) '(:mode :tab :header)))
                   (null nelisp-gui-pango--region)
                   (null nelisp-gui-pango--row-paint-overlays)
                   (or (zerop (emacs-redisplay-glyph-row-number-columns glyph-row))
                       nelisp-gui-pango--row-number-field)
                   (list input width
                         (emacs-redisplay-glyph-row-direction glyph-row)
                         (emacs-redisplay-glyph-row-hash glyph-row)
                         nelisp-gui-pango--row-number-field
                         nelisp-gui-pango-cell-width nelisp-gui-pango-font
                         emacs-redisplay--face-generation)))
         (cached (and key (gethash key nelisp-gui-pango--row-runs-cache :missing)))
         (runs (if (or (null key) (eq cached :missing))
                   (let ((runs (nelisp-gui-pango--row-runs glyph-row width)))
                     (when key
                       (when (>= (hash-table-count nelisp-gui-pango--row-runs-cache) 256)
                         (clrhash nelisp-gui-pango--row-runs-cache))
                       (puthash key runs nelisp-gui-pango--row-runs-cache))
                     runs)
                 cached)))
    (dolist (run runs)
      (let ((text (nth 0 run)) (face (nth 1 run)) (start (nth 2 run))
            (span (nth 3 run)) (offset (nth 4 run)) (advance (nth 5 run))
            (family (nth 6 run)) (size (nth 7 run)))
        (unless (and nelisp-gui-pango--row-paint-pixels
                     (let ((x (+ (* start nelisp-gui-pango-cell-width)
                                 (or offset 0))))
                       (or (>= x (cdr nelisp-gui-pango--row-paint-pixels))
                           (<= (+ x (or advance
                                        (* span nelisp-gui-pango-cell-width)))
                               (car nelisp-gui-pango--row-paint-pixels)))))
          (nelisp-gui-pango-run r text
                               (if row-face (nelisp-gui-pango--merge-paint-face row-face face) face)
                               (+ left start) top span
                               offset advance family size)
          (when (nth 8 run)
            (let ((x (+ nelisp-gui-pango--row-inset
                        (* (+ left start) nelisp-gui-pango-cell-width)
                        (or offset 0)))
                  (y (+ (* top nelisp-gui-pango-line-height)
                        nelisp-gui-pango--body-y-offset
                        (or nelisp-gui-pango--row-y-offset 0))))
              (nelisp-gui-pango--draw-image
               r (nth 8 run)
               (nelisp-gui-pango--image-box
                (nth 8 run) x y nelisp-gui-pango-baseline)
               x y advance (or nelisp-gui-pango--current-row-height
                               nelisp-gui-pango-line-height)))))))
    (when nelisp-gui-pango--region
      (nelisp-gui-pango--paint-region-extend r glyph-row runs left top width))))

(defvar nelisp-gui-pango--region-extend-cache nil
  "(TICK . EXTEND) for the `region' face's :extend attribute.")

(defun nelisp-gui-pango--region-extend-p ()
  "Return non-nil when the `region' face extends to the window edge."
  (let ((tick (and (boundp 'emacs-cc-xfaces-1-change-tick)
                   emacs-cc-xfaces-1-change-tick)))
    (if (and tick (eql (car nelisp-gui-pango--region-extend-cache) tick))
        (cdr nelisp-gui-pango--region-extend-cache)
      (let ((extend (and (fboundp 'face-attribute)
                         (eq t (condition-case nil
                                   (face-attribute 'region :extend (selected-frame) t)
                                 (error nil))))))
        (setq nelisp-gui-pango--region-extend-cache (cons tick extend))
        extend))))

(defun nelisp-gui-pango--paint-region-extend (r glyph-row runs left top _used)
  "Fill GLYPH-ROW after its text with the region color, as GNU's :extend.
GNU extends the region face past the end of a line whose newline is in
the region."
  (let ((region nelisp-gui-pango--region)
        (end (emacs-redisplay-glyph-row-end-pos glyph-row)))
    (when (and end
               (not (memq (car-safe nelisp-gui-pango--row-input) '(:mode :tab :header)))
               (not (emacs-redisplay-glyph-row-continuation-p glyph-row))
               (eq (emacs-redisplay-glyph-row-direction glyph-row) 'left-to-right)
               ;; END follows the row's newline.
               (progn (setq end (+ end (or nelisp-gui-pango--row-pos-delta 0) -1))
                      (and (<= (car region) end) (< end (cdr region))))
               (nelisp-gui-pango--region-extend-p))
      (let* ((cell nelisp-gui-pango-cell-width)
             (text-end (* left cell)))
        (dolist (run runs)
          (setq text-end
                (max text-end
                     (+ (* (+ left (nth 2 run)) cell) (or (nth 4 run) 0)
                        (or (nth 5 run) (* (nth 3 run) cell))))))
        (let ((x (+ nelisp-gui-pango--row-inset text-end))
              ;; The glyph vector spans the window's text columns.
              (x-end (+ nelisp-gui-pango--row-inset
                        (* (+ left (length (emacs-redisplay-glyph-row-glyphs glyph-row)))
                           cell)))
              (y (+ (* top nelisp-gui-pango-line-height)
                    nelisp-gui-pango--body-y-offset
                    (or nelisp-gui-pango--row-y-offset 0))))
          (when (< x x-end)
            (nelisp-gui-pango--source
             r (nelisp-gui-pango--color (nelisp-gui-pango--region-background) nil))
            (nelisp-gui-pango--rect
             r x y (- x-end x)
             (or nelisp-gui-pango--current-row-height nelisp-gui-pango-line-height))
            (nelisp-gui-xcb-fast-call "cairo_fill" [:void :pointer] (aref r 1))))))))

(defun nelisp-gui-pango--paint-mode-line-cells
    (r glyph-row columns left top row-height row-y-offset)
  "Repaint selected mode-line COLUMNS through the normal glyph row painter."
  (let ((columns (sort (delete-dups (copy-sequence columns)) #'<))
        (glyphs (emacs-redisplay-glyph-row-glyphs glyph-row))
        (nelisp-gui-pango--row-cleared nil)
        (nelisp-gui-pango--row-y-offset row-y-offset)
        (nelisp-gui-pango--current-row-height row-height)
        (nelisp-gui-pango--mode-line-run t))
    (while columns
      (let* ((start (car columns)) (end start) (rest (cdr columns)))
        (while (and rest (= (car rest) (1+ end)))
          (setq end (car rest) rest (cdr rest)))
        (let* ((count (1+ (- end start)))
               (subset (make-vector count nil))
               (temporary
                (emacs-redisplay--make-glyph-row
                 :glyphs subset :used count :direction 'left-to-right)))
          (dotimes (index count)
            (aset subset index (aref glyphs (+ start index))))
          ;; The normal row painter supplies the same face, glyph advances,
          ;; row inset and pixel x used by a complete mode-line repaint.
          (nelisp-gui-pango-row r temporary (+ left start) top count))
        (setq columns rest)))
    t))


;; GNU keeps a pixel width for each window: a split gives the new window a
;; whole number of columns and leaves the rest to the old one.  The tree
;; here counts columns only, and they can add up to one more cell than the
;; pixels hold.
(defun nelisp-gui-pango--split-shares (children horizontal span total)
  "Return the pixel extents of CHILDREN sharing SPAN, TOTAL units in all."
  (let* ((units (mapcar (if horizontal #'emacs-window-total-cols
                          #'emacs-window-total-lines)
                        children))
         (cell (and horizontal (emacs-frame-frame-char-width
                                (nelisp-gui-pango--current-frame))))
         (excess (if cell (- (* (apply #'+ units) cell) span) 0))
         (count (length units))
         (largest (apply #'max units)))
    (cond
     ;; No whole number of cells to keep: proportional shares.
     ((or (<= excess 0) (>= excess cell) (< count 2))
      (mapcar (lambda (size) (floor (* span size) total)) units))
     ;; `balance-windows' on three or more: equal pixels, the rest first.
     ((and (> count 2) (= largest (apply #'min units)))
      (let ((each (/ span count)))
        (cons (- span (* each (1- count))) (make-list (1- count) each))))
     ;; The first window holds the odd pixels, as the one the others were
     ;; split from; of two, the second does when it is the wider one.
     (t
      (let ((holder (if (and (= count 2) (> (nth 1 units) (nth 0 units))) 1 0))
            (index -1))
        (mapcar (lambda (size)
                  (setq index (1+ index))
                  (- (* size cell) (if (= index holder) excess 0)))
                units))))))

(defun nelisp-gui-pango--collect-window-boxes (node left right &optional realized)
  "Return physical X boxes for NODE and its descendants within LEFT..RIGHT."
  (if (emacs-window-leaf-p node)
      (list (list node left right))
    (let* ((children (emacs-window-children node))
           (horizontal (eq (emacs-window-direction node) 'horizontal))
           (span (- right left))
           (total (max 1 (if horizontal (emacs-window-total-cols node)
                           (emacs-window-total-lines node))))
           ;; Children on top of each other all get the full width.
           (shares (and horizontal
                        (nelisp-gui-pango--split-shares
                         children horizontal span total)))
           (remaining span)
           (offset 0)
           (rest children)
           (boxes nil))
      (while rest
        (let* ((child (car rest))
               (extent
                (if (and horizontal (cdr rest))
                    (or (and horizontal realized
                             (emacs-window-window-parameter
                              child 'emacs-window--realized-pixel-width))
                        (nth (- (length children) (length rest)) shares))
                  remaining)))
          (setq boxes
                (append boxes
                        (if horizontal
                            (nelisp-gui-pango--collect-window-boxes
                             child (+ left offset) (+ left offset extent) realized)
                          (nelisp-gui-pango--collect-window-boxes
                           child left right realized)))
                remaining (- remaining extent)
                offset (+ offset extent)
                rest (cdr rest))))
      boxes)))
(defvar emacs-window--decorations-dirty)
(defvar emacs-window--any-decoration)

;; The frame's fringe widths while a painter has the two fringe variables
;; bound to one window's widths.
(defvar nelisp-gui-pango--frame-fringes nil)

(defun nelisp-gui-pango--window-decorations (window frame)
  "Return WINDOW's fringes and vertical scroll bar on FRAME.
This is the one reader of the per-window settings: a plist with
:left-fringe, :right-fringe, :scrollbar-width (pixels), :side (left,
right or nil) and :excess (pixels beyond the frame's defaults)."
  (let* ((frame-left (if nelisp-gui-pango--frame-fringes
                         (car nelisp-gui-pango--frame-fringes)
                       nelisp-gui-pango-left-fringe))
         (frame-right (if nelisp-gui-pango--frame-fringes
                          (cdr nelisp-gui-pango--frame-fringes)
                        nelisp-gui-pango-right-fringe))
         (frame-side (let ((side (emacs-frame-frame-parameter
                                  frame 'vertical-scroll-bars)))
                       (and (memq side '(left right)) side)))
         (theme-width (max 0 (or (and (fboundp 'nelisp-gui-scrollbar-width)
                                      (nelisp-gui-scrollbar-width))
                                 0)))
         (frame-bar (if frame-side theme-width 0)))
    (if (not emacs-window--any-decoration)
        (list :left-fringe frame-left :right-fringe frame-right
              :scrollbar-width frame-bar
              :side (and (> frame-bar 0) frame-side) :excess 0)
      (let* ((parameters (emacs-window-parameters window))
             (fringes (cdr (assq 'emacs-window--fringes parameters)))
             (bars (cdr (assq 'emacs-window--scroll-bars parameters)))
             (side (cond ((not bars) frame-side)
                         ((eq (nth 1 bars) t) frame-side)
                         (t (nth 1 bars))))
             (bar (cond ((not side) 0)
                        ((car bars))
                        (t theme-width)))
             (left (or (car fringes) frame-left))
             (right (or (nth 1 fringes) frame-right)))
        (list :left-fringe left :right-fringe right
              :scrollbar-width bar :side (and (> bar 0) side)
              :excess (- (+ left right bar)
                         (+ frame-left frame-right frame-bar)))))))

(defun nelisp-gui-pango--window-geometry (window frame)
  "Return WINDOW's shared frame-pixel intervals on FRAME.
Split-node proportions place pixel boxes from the root to each leaf.  This
keeps a parent's rightmost leaf inside its parent when the opposite subtree
contains further splits."
  (let* ((edges (emacs-window-window-edges window))
         (left-column (nth 0 edges))
         (top-pixels (emacs-frame-pixels-body-y (nth 1 edges) frame))
         (bottom-pixels (emacs-frame-pixels-body-y (nth 3 edges) frame))
         (cell-width (emacs-frame-frame-char-width frame))
         (frame-width (emacs-frame-frame-pixel-width frame))
         (border (nelisp-gui-pango--frame-internal-border-width frame))
         (content-width (max 1 (- frame-width (* 2 border))))
         (root (let ((node window))
                 (while (emacs-window-parent node)
                   (setq node (emacs-window-parent node)))
                 node))
         (layout (emacs-window-window-parameter
                  root 'emacs-window--realized-layout))
         (realized
          (and layout
               (equal layout (list frame-width cell-width))
               (emacs-window--realized-pixel-layout-valid-p root)))
         (boxes (nelisp-gui-pango--collect-window-boxes
                 root 0 content-width realized))
         (decorations (nelisp-gui-pango--window-decorations window frame))
         (side (plist-get decorations :side))
         ;; GNU reserves the scroll-bar column in the minibuffer window too
         ;; (blank there; `window-scroll-bars' and `window-body-width' of
         ;; the minibuffer equal a body window's), so the echo area and
         ;; minibuffer wrap at the same column as other windows.
         (scrollbar-width (plist-get decorations :scrollbar-width))
         (left-fringe (plist-get decorations :left-fringe))
         (right-fringe (plist-get decorations :right-fringe)))
    (let* ((box (cdr (assq window boxes)))
           (box-left (+ border (or (car box) 0)))
           (box-right (+ border (or (cadr box) content-width)))
           (bar-left (if (eq side 'left) scrollbar-width 0))
           (bar-right (if (eq side 'right) scrollbar-width 0))
           (left (+ box-left bar-left))
           (right (- box-right bar-right))
           (bar-x (cond ((eq side 'left) box-left)
                        ((eq side 'right) right)
                        (t right)))
           (margin (* nelisp-gui-pango-margin cell-width))
           (text-left (+ left left-fringe margin))
           (text-right (- right right-fringe margin)))
      (list :left left :right right :top top-pixels :bottom bottom-pixels
            :box-left box-left :box-right box-right
            :text-left text-left :text-right text-right
            :grid-origin (- text-left (* left-column cell-width))
            :scrollbar-x bar-x :scrollbar-width scrollbar-width
            :left-fringe left-fringe :right-fringe right-fringe))))

;;; GNU font queries for the XCB frame.  The batch providers answer for a
;;; text terminal ("Window system frame should be used"); GNU code such as
;;; `window-font-width' (used by isearch through `window-max-chars-per-line')
;;; needs the realized default font of a window-system frame.

(defvar nelisp-gui-pango--native-face-font nil)
(defvar nelisp-gui-pango--native-font-info nil)
(defvar nelisp-gui-frontend--xcb)
(defvar nelisp-gui-frontend--renderer)
(defvar nelisp-gui-frontend--paint-needed)

(defun nelisp-gui-pango--gui-frame-p (frame)
  "Return non-nil when FRAME (nil = selected) is the XCB frame."
  (and (not (eq frame t))
       (let ((shared (and (fboundp 'emacs-frame-shared-twin)
                          (fboundp 'emacs-frame-backend)
                          (ignore-errors
                            (emacs-frame-shared-twin (or frame (selected-frame)))))))
         (if shared
             (eq (emacs-frame-backend shared) 'xcb)
           (ignore-errors (display-graphic-p frame))))))

(defun nelisp-gui-pango--clear-window-font-height-cache (&rest _)
  "Discard cached public window-font heights after font or face changes."
  (clrhash nelisp-gui-pango--window-font-height-cache))

(defun nelisp-gui-pango--window-font-height-cached (original &rest args)
  "Cache ORIGINAL window-font height for stable XCB window face inputs."
  (let* ((window (or (car args) (selected-window)))
         (frame (and (fboundp 'window-frame)
                     (ignore-errors (window-frame window))))
         (buffer (and window (ignore-errors (window-buffer window)))))
    (if (not (and window (nelisp-gui-pango--gui-frame-p frame)))
        (apply original args)
      (let* ((face (or (cadr args) 'default))
             (character (nth 2 args))
             (remapping (and buffer
                             (and (boundp 'face-remapping-alist) (buffer-local-value 'face-remapping-alist buffer))))
             (key (list face character remapping))
             (per-window (gethash window nelisp-gui-pango--window-font-height-cache))
             (cached (if per-window
                         (gethash key per-window 'missing)
                       'missing)))
        (if (not (eq cached 'missing))
            cached
          (let ((height (apply original args)))
            (when (numberp height)
              (when (>= (hash-table-count nelisp-gui-pango--window-font-height-cache) 64)
                (clrhash nelisp-gui-pango--window-font-height-cache))
              (unless per-window
                (setq per-window (make-hash-table :test #'equal))
                (puthash window per-window nelisp-gui-pango--window-font-height-cache))
              (puthash key height per-window))
            height))))))

(defvar nelisp-gui-pango--foundry-cache nil
  "Alist of font family and the foundry Fontconfig gives for it.")

(defun nelisp-gui-pango--foundry (family)
  "Return FAMILY's foundry as GNU's font names spell it, or \"*\"."
  (or (cdr (assoc family nelisp-gui-pango--foundry-cache))
      (let ((foundry (or (and (fboundp 'emacs-font-ffi-fontconfig-match)
                              (plist-get (emacs-font-ffi-fontconfig-match
                                          family nil ?a)
                                         :foundry))
                         "*")))
        (push (cons family (format "%s" foundry))
              nelisp-gui-pango--foundry-cache)
        (format "%s" foundry))))

(defun nelisp-gui-pango--xlfd-name (family pixel-size weight style)
  "Return a normalized XLFD-style name for realized font attributes."
  (format "-%s-%s-%s-%s-normal-*-%d-*-*-*-m-0-iso10646-1"
          (nelisp-gui-pango--foundry family)
          family
          (cond ((>= weight 700) "bold") ((<= weight 300) "light") (t "regular"))
          (pcase style (1 "oblique") (2 "italic") (_ "normal"))
          (round pixel-size)))

(defun nelisp-gui-pango-font-name ()
  "Return an XLFD name for the realized default font, as GNU's `face-font'."
  (nelisp-gui-pango--xlfd-name
   (or nelisp-gui-pango--realized-family nelisp-gui-pango-font)
   (or nelisp-gui-pango--realized-font-size nelisp-gui-pango-font-size)
   nelisp-gui-pango--font-weight nelisp-gui-pango--font-style))

(defun nelisp-gui-pango--font-resize-inhibited-p ()
  "Return non-nil when GNU's font change should preserve the frame pixels."
  (or nelisp-gui-pango--keep-frame-pixels
      (and (boundp 'frame-inhibit-implied-resize)
           (or (eq frame-inhibit-implied-resize t)
               (and (listp frame-inhibit-implied-resize)
                    (memq 'font frame-inhibit-implied-resize))))))

(defun nelisp-gui-pango--resize-for-font (frame columns lines pixel-width pixel-height)
  "Resize FRAME after a font change using GNU's implied-resize policy."
  (when (and (fboundp 'emacs-frame-pixels-resize)
             (fboundp 'emacs-frame-menu-bar-lines))
    (let* ((menu-lines (max 0 (emacs-frame-menu-bar-lines frame)))
           (saved-menu-height
            (let ((height (and (> menu-lines 0)
                               (emacs-frame-frame-parameter
                                frame 'menu-bar-pixel-height))))
              (and (integerp height) (> height 0) height)))
           (menu-height (if (> menu-lines 0)
                            (or saved-menu-height
                                (+ nelisp-gui-pango-line-height 9))
                          0))
           (toolbar-height
            (and (fboundp 'emacs-frame-tool-bar-pixel-height)
                 (emacs-frame-tool-bar-pixel-height frame)))
           (toolbar-height (max 0 (or toolbar-height 0)))
           (extra-width (max 0 (or (emacs-frame-frame-parameter
                                   frame 'pixel-extra-width) 0)))
           (preserve-pixels (nelisp-gui-pango--font-resize-inhibited-p))
           (width (if preserve-pixels pixel-width
                    (+ (* columns nelisp-gui-pango-cell-width) extra-width)))
           (height (if preserve-pixels pixel-height
                     (+ (* (max 2 lines) nelisp-gui-pango-line-height)
                        menu-height toolbar-height))))
      (unless saved-menu-height
        (emacs-frame-set-frame-parameter
         frame 'menu-bar-pixel-height
         (and (> menu-lines 0) menu-height)))
      (when (fboundp 'emacs-frame-tool-bar-pixel-height)
        (setf (emacs-frame-tool-bar-pixel-height frame) toolbar-height))
      (emacs-frame-pixels-resize
       frame width height
       (and (fboundp 'nelisp-gui-frontend--window-tree-lines)
            (nelisp-gui-frontend--window-tree-lines lines)))
      (when (and (boundp 'nelisp-gui-frontend--xcb) nelisp-gui-frontend--xcb
                 (boundp 'nelisp-gui-frontend--renderer)
                 nelisp-gui-frontend--renderer)
        (nelisp-gui-xcb-resize-width nelisp-gui-frontend--xcb width)
        (nelisp-gui-xcb-resize-height nelisp-gui-frontend--xcb height)
        (nelisp-gui-xcb-call "cairo_xcb_surface_set_size"
                             [:void :pointer :sint32 :sint32]
                             (aref nelisp-gui-frontend--renderer 0) width height)
        (setq nelisp-gui-frontend--paint-needed t
              nelisp-gui-pango-force-paint t)))))

;; GNU's realized default face carries a font object, and its weight, slant
;; and width are the font's wherever the face spec leaves them at the default.
(defun nelisp-gui-pango--realize-default-face-font (frame)
  "Store the realized font object and its style on FRAME's default face."
  (let ((object (let ((nelisp-gui-pango-font-size
                       nelisp-gui-pango--realized-font-size))
                  (nelisp-gui-pango--font-object-for-family-char
                   nelisp-gui-pango--realized-family ?a))))
    (when object
      ;; The fontconfig match carries no style: name the requested one.
      (let ((data (copy-sequence (aref object 1))))
        (setq data (plist-put data :weight
                              (cond
                               ((>= nelisp-gui-pango--font-weight 700) 'bold)
                               ((> nelisp-gui-pango--font-weight 400) 'medium)
                               (t 'regular))))
        (setq data (plist-put data :slant
                              (if (> nelisp-gui-pango--font-style 0)
                                  'italic
                                'normal)))
        (setq data (plist-put data :width 'normal))
        (setq data (plist-put data :size (plist-get data :pixel-size)))
        (setq object (vector 'font-object data)))
      ;; The attribute store is written directly: the public setters would
      ;; re-enter the font change hooks.
      (emacs-cc-xfaces-1--set-attribute 'default :font object frame)
      (dolist (attribute '(:weight :slant :width))
        (let ((value (font-get object attribute)))
          (when (and value
                     (memq (internal-get-lisp-face-attribute
                            'default attribute frame)
                           '(unspecified normal regular)))
            (emacs-cc-xfaces-1--set-attribute
             'default attribute value frame))))
      (let ((foundry (font-get object :foundry)))
        (when foundry
          (emacs-cc-xfaces-1--set-attribute
           'default :foundry (format "%s" foundry) frame))))))

(defun nelisp-gui-pango--refresh-font (&optional font)
  "Re-realize the selected XCB frame's default font only after it changes."
  (nelisp-gui-pango--clear-window-font-height-cache)
  (let ((renderer (and (boundp 'nelisp-gui-frontend--renderer)
                       nelisp-gui-frontend--renderer))
        (frame (and (fboundp 'emacs-frame-selected-frame)
                    (emacs-frame-selected-frame))))
    (when (and renderer frame (not nelisp-gui-pango--font-refreshing))
      (when font
        (let ((nelisp-gui-pango--font-refreshing t))
          (nelisp-gui-pango--apply-font-parameter-to-face font frame)))
      (let ((settings (nelisp-gui-pango--font-settings font frame)))
        ;; This comparison is deliberately before Fontconfig, description
        ;; allocation, metrics, frame sizing, or repaint scheduling. Theme
        ;; loaders can recalculate many faces that leave these values alone.
        (unless (equal settings nelisp-gui-pango--requested-font-settings)
          (let* ((columns (emacs-frame-frame-width frame))
                 (lines (emacs-frame-frame-height frame))
                 (pixel-width (emacs-frame-frame-pixel-width frame))
                 (pixel-height (emacs-frame-frame-pixel-height frame))
                 (requested-family (or (nth 0 settings) nelisp-gui-pango-font))
                 (realized-family (or (nelisp-gui-pango--fontconfig-family
                                       requested-family)
                                      requested-family))
                 (size (max 1.0 (or (nth 1 settings)
                                    nelisp-gui-pango-font-size)))
                 (weight (or (nth 2 settings) 400))
                 (style (or (nth 3 settings) 0)))
            (setq nelisp-gui-pango--default-monospace-p
                  (equal (downcase (or requested-family ""))
                         nelisp-gui-pango--default-font))
            (if (and (equal realized-family nelisp-gui-pango--realized-family)
                     (= size nelisp-gui-pango-font-size)
                     (= weight nelisp-gui-pango--font-weight)
                     (= style nelisp-gui-pango--font-style))
                ;; An alias can change while resolving to the same realized
                ;; font; remember the request without rebuilding the renderer.
                (setq nelisp-gui-pango--requested-font-settings settings)
              (let* ((description (aref renderer 3))
                     (layout (aref renderer 2))
                     (cache (aref renderer 11))
                     (nelisp-gui-pango--font-refreshing t))
                (setq nelisp-gui-pango-font realized-family
                      nelisp-gui-pango--realized-family realized-family
                      nelisp-gui-pango-font-size size
                      nelisp-gui-pango--font-weight weight
                      nelisp-gui-pango--font-style style
                      nelisp-gui-pango--realized-font-size
                      (* size (/ nelisp-gui-pango-dpi 96.0)))
                (nelisp-gui-pango--clear-layouts renderer)
                (nelisp-gui-pango--clear-content-layouts renderer)
                (dotimes (index 4)
                  (when (aref cache index)
                    (nelisp-gui-xcb-call "pango_font_description_free"
                                         [:void :pointer] (aref cache index))
                    (aset cache index nil)))
                (nelisp-gui-pango--set-description-family description realized-family)
                (nelisp-gui-xcb-call "pango_font_description_set_weight"
                                     [:void :pointer :sint32] description weight)
                (nelisp-gui-xcb-call "pango_font_description_set_style"
                                     [:void :pointer :sint32] description style)
                (nelisp-gui-xcb-call "pango_font_description_set_absolute_size"
                                     [:void :pointer :double] description
                                     (* 1024.0 nelisp-gui-pango--realized-font-size))
                (nelisp-gui-xcb-call "pango_layout_set_font_description"
                                     [:void :pointer :pointer] layout description)
                (let ((metrics (nelisp-gui-pango--cell-metrics layout renderer)))
                  (setq nelisp-gui-pango-cell-width (max 1 (car metrics))
                        nelisp-gui-pango-line-height (max 1 (cdr metrics))
                        nelisp-gui-pango-baseline
                        (/ (nelisp-gui-xcb-call "pango_layout_get_baseline"
                                                [:sint32 :pointer] layout) 1024.0)))
                (emacs-frame-set-frame-parameter frame 'char-width
                                                 nelisp-gui-pango-cell-width)
                (emacs-frame-set-frame-parameter frame 'char-height
                                                 nelisp-gui-pango-line-height)
                (let ((name (nelisp-gui-pango-font-name)))
                  (setq nelisp-gui-pango--published-font-name name)
                  (emacs-frame-set-frame-parameter frame 'font name))
                (nelisp-gui-pango--resize-for-font
                 frame columns lines pixel-width pixel-height)
                (setq nelisp-gui-pango--requested-font-settings settings
                      nelisp-gui-pango--color-cache nil
                      nelisp-gui-pango-force-paint t
                      nelisp-gui-frontend--paint-needed t)))))
        (nelisp-gui-pango--realize-default-face-font (selected-frame))))))

(defun nelisp-gui-pango--face-font-changed (face frame &rest attributes)
  "Refresh the GUI renderer after a default-face font attribute change."
  (nelisp-gui-pango--clear-window-font-height-cache)
  (when (and (not nelisp-gui-pango--font-refreshing)
             (eq face 'default)
             (or (null frame) (not (eq frame t))
                 (and (fboundp 'selected-frame) (eq frame (selected-frame))))
             (or (null attributes)
                 (let ((tail attributes) (changed nil))
                   (while (and tail (consp (cdr tail)))
                     (when (memq (car tail) '(:font :family :height :weight :slant))
                       (setq changed t))
                     (setq tail (cddr tail)))
                   changed)))
    (nelisp-gui-pango--refresh-font (plist-get attributes :font))))

(defun nelisp-gui-pango--set-frame-font-changed (&rest _)
  "Refresh the GUI renderer after GNU's `set-frame-font' finishes."
  (nelisp-gui-pango--refresh-font))

(defun nelisp-gui-pango--apply-font-parameter-to-face (font frame)
  "Apply FONT's family and size to the default face on FRAME."
  (let* ((parsed (nelisp-gui-pango--font-parameter font))
         (family (nth 0 parsed))
         (size (nth 1 parsed))
         (unit (nth 2 parsed))
         (fields (and (stringp font) (string-prefix-p "-" font)
                      (split-string (substring font 1) "-" nil)))
         (weight-name (and fields (nth 2 fields)))
         (style-name (and fields (nth 3 fields)))
         (height (and size
                      (if (eq unit 'point)
                          (let* ((dpi (max 1 (or nelisp-gui-pango-dpi 96)))
                                 (pixels (round (* size dpi (/ 1.0 72.0)))))
                            (round (* pixels 720.0 (/ 1.0 dpi))))
                        (round (* size 720.0)
                               (max 1 (or nelisp-gui-pango-dpi 96))))))
         (native-frame (or (and (fboundp 'emacs-frame-p) (emacs-frame-p frame)
                                (fboundp 'emacs-frame-native-twin)
                                (emacs-frame-native-twin frame))
                           (and (not (and (fboundp 'emacs-frame-p)
                                          (emacs-frame-p frame))) frame)))
         (attributes nil))
    (when (stringp family)
      (setq attributes (append attributes (list :family family))))
    (when (and (numberp height) (> height 0))
      (setq attributes (append attributes (list :height height))))
    (when (and weight-name (intern-soft weight-name))
      (setq attributes
            (append attributes
                    (list :weight (intern-soft weight-name)))))
    (when (and style-name (intern-soft style-name))
      (setq attributes
            (append attributes
                    (list :slant (intern-soft style-name)))))
    (when (and attributes (fboundp 'set-face-attribute))
      (apply #'set-face-attribute 'default native-frame attributes))))

(defun nelisp-gui-pango--frame-parameter-changed (frame parameter &rest _)
  "Refresh the GUI renderer when the frame's `font' parameter changes."
  (when (and (eq parameter 'font) (not nelisp-gui-pango--font-refreshing)
             (nelisp-gui-pango--gui-frame-p frame))
    (nelisp-gui-pango--refresh-font
     (emacs-frame-frame-parameter (or frame (emacs-frame-selected-frame)) 'font))))

(defun nelisp-gui-pango--colors-changed (frame parameters)
  "Repaint FRAME fully when PARAMETERS include its default colors.
Rows already painted keep their old background until a full paint."
  (when (and (or (assq 'background-color parameters)
                 (assq 'foreground-color parameters))
             (nelisp-gui-pango--gui-frame-p frame))
    (setq nelisp-gui-pango-force-paint t)
    (when (boundp 'nelisp-gui-frontend--paint-needed)
      (setq nelisp-gui-frontend--paint-needed t))))

(defun nelisp-gui-pango--public-frame-parameter-changed
    (frame parameter value &rest _)
  "Refresh after the public `set-frame-parameter' changes FONT or colors."
  (nelisp-gui-pango--colors-changed frame (list (cons parameter value)))
  (when (and (eq parameter 'font) (not nelisp-gui-pango--font-refreshing)
             (nelisp-gui-pango--gui-frame-p frame))
    (nelisp-gui-pango--refresh-font value)))

(defun nelisp-gui-pango--frame-parameters-changed (frame parameters &rest _)
  "Refresh after bulk frame parameter changes that include `font'."
  (when (and (assq 'font parameters)
             (not nelisp-gui-pango--font-refreshing))
    (nelisp-gui-pango--frame-parameter-changed frame 'font)))

(defun nelisp-gui-pango--public-frame-parameters-changed
    (frame parameters &rest _)
  "Refresh after public bulk frame parameters change FONT or colors."
  (nelisp-gui-pango--colors-changed frame parameters)
  (let ((font (assq 'font parameters)))
    (when font
      (nelisp-gui-pango--public-frame-parameter-changed
       frame 'font (cdr font)))))

(defun nelisp-gui-pango--set-frame-font-around
    (original font &optional keep-size frames inhibit-customize)
  "Run ORIGINAL `set-frame-font' and realize FONT on the XCB renderer."
  (let ((nelisp-gui-pango--keep-frame-pixels keep-size))
    (let ((result (funcall original font keep-size frames inhibit-customize)))
      (when (nelisp-gui-pango--gui-frame-p (selected-frame))
        (nelisp-gui-pango--refresh-font font))
      result)))

(defun nelisp-gui-pango--theme-changed (&rest _)
  "Refresh the GUI default font after a theme operation."
  (nelisp-gui-pango--refresh-font))

(defun nelisp-gui-pango--font-spec-p (font)
  "Return non-nil when FONT is the public Lisp font-spec representation."
  (and (consp font) (eq (car font) 'emacs-cc-font-2--font-spec)))

(defun nelisp-gui-pango--font-spec-property (font property)
  "Return PROPERTY from public FONT spec without calling a native font API."
  (when (nelisp-gui-pango--font-spec-p font)
    (plist-get (cddr font) property)))

(defun nelisp-gui-pango--font-spec-size (font)
  "Return FONT's requested size in pixels."
  (let ((height (nelisp-gui-pango--font-spec-property font :height))
        (size (nelisp-gui-pango--font-spec-property font :size)))
    (cond ((and (numberp height) (> height 0)) (* height (/ 4.0 30.0)))
          ((and (numberp size) (> size 0)) (* size (/ 4.0 3.0)))
          (t (or nelisp-gui-pango--realized-font-size
                 nelisp-gui-pango-font-size)))))

(defun nelisp-gui-pango--font-entity (family pixel-size &optional weight style)
  "Build a small GNU-compatible font entity for FAMILY and its Pango metrics."
  (let ((name (nelisp-gui-pango--xlfd-name family pixel-size
                                           (or weight 400) (or style 0))))
    (vector 'font-entity
            (list :family family :name name :size pixel-size
                  :weight (or (nelisp-gui-pango--weight-value weight) 'normal)
                  :slant (or style 0) :type 'opentype))))

(defun nelisp-gui-pango--family-matches (pattern family)
  "Return non-nil when font family PATTERN matches FAMILY."
  (or (null pattern)
      (equal pattern "")
      (condition-case nil
          (string-match-p (wildcard-to-regexp pattern) family)
        (error (equal (downcase pattern) (downcase family))))))

(defun nelisp-gui-pango--matching-families (family &optional prefix)
  "Return only installed Pango families matching FAMILY."
  (let* ((families (nelisp-gui-pango-font-family-list))
         (pattern (if (and prefix (stringp family)
                           (not (string-match-p "[*?]" family)))
                      (concat family "*")
                    family))
         matches)
    (dolist (candidate families)
      (when (nelisp-gui-pango--family-matches pattern candidate)
        (push candidate matches)))
    (nreverse matches)))

(defun nelisp-gui-pango--layout-font-metrics (family pixel-size weight style)
  "Measure FAMILY at PIXEL-SIZE and return width, height, baseline, family."
  (let* ((map (nelisp-gui-xcb-call "pango_cairo_font_map_get_default" [:pointer]))
         (context (nelisp-gui-xcb-call "pango_font_map_create_context"
                                       [:pointer :pointer] map))
         (layout (nelisp-gui-xcb-call "pango_layout_new" [:pointer :pointer] context))
         (desc-owner (nl-ffi-memory-cstring (encode-coding-string family 'utf-8)))
         (description (nelisp-gui-xcb-call
                       "pango_font_description_from_string" [:pointer :pointer]
                       (nl-ffi-memory-address desc-owner)))
         (metrics nil))
    (unwind-protect
        (progn
          (nelisp-gui-xcb-call "pango_cairo_context_set_resolution"
                               [:void :pointer :double] context
                               (float (or nelisp-gui-pango-dpi 96)))
          (nelisp-gui-xcb-call "pango_font_description_set_weight"
                               [:void :pointer :sint32] description weight)
          (nelisp-gui-xcb-call "pango_font_description_set_style"
                               [:void :pointer :sint32] description style)
          (nelisp-gui-xcb-call "pango_font_description_set_absolute_size"
                               [:void :pointer :double] description
                               (* 1024.0 pixel-size (/ nelisp-gui-pango-dpi 96.0)))
          (nelisp-gui-xcb-call "pango_layout_set_font_description"
                               [:void :pointer :pointer] layout description)
          (nelisp-gui-pango--text layout nelisp-gui-pango--metric-sample)
          (let ((size (nelisp-gui-pango--size layout))
                (baseline (nelisp-gui-xcb-call "pango_layout_get_baseline"
                                               [:sint32 :pointer] layout)))
            (setq metrics (list (max 1 (round (/ (float (car size))
                                                 (length nelisp-gui-pango--metric-sample))))
                                (cdr size) (/ baseline 1024.0)
                                (or (nelisp-gui-pango--fontconfig-family family)
                                    family)))))
      (nl-ffi-memory-release desc-owner)
      (when (> description 0)
        (nelisp-gui-xcb-call "pango_font_description_free" [:void :pointer] description))
      (when (> layout 0)
        (nelisp-gui-xcb-call "g_object_unref" [:void :pointer] layout))
      (when (> context 0)
        (nelisp-gui-xcb-call "g_object_unref" [:void :pointer] context)))
    metrics))

(defun nelisp-gui-pango--font-info-copy (info)
  "Return a mutable copy of FONT-INFO vector INFO and its nested values."
  (let ((copy (copy-sequence info)))
    (dotimes (index 2)
      (when (stringp (aref copy index))
        (aset copy index (copy-sequence (aref copy index)))))
    (when (listp (aref copy 13))
      (aset copy 13 (copy-tree (aref copy 13))))
    copy))

(defun nelisp-gui-pango--font-info-vector (name family pixel-size weight style)
  "Return GNU's FONT-INFO vector for NAME as realized by Pango."
  (let* ((key (list (and (stringp name) (copy-sequence name))
                    (and (stringp family) (copy-sequence family))
                    pixel-size weight style nelisp-gui-pango-dpi))
         (cached (gethash key nelisp-gui-pango--font-info-cache 'missing)))
    (if (not (eq cached 'missing))
        (nelisp-gui-pango--font-info-copy cached)
      (let* ((metrics (nelisp-gui-pango--layout-font-metrics
                       family pixel-size weight style))
             (actual-family (nth 3 metrics))
             (width (max 1 (nth 0 metrics)))
             (height (max 1 (nth 1 metrics)))
             (ascent (min height (max 0 (round (nth 2 metrics)))))
             (name (or name (nelisp-gui-pango--xlfd-name
                             actual-family pixel-size weight style)))
             (result (vector name name (round pixel-size) height 0 0 0 width ascent
                             (- height ascent) width width nil (list 'opentype))))
        ;; Font queries happen repeatedly from mode-line forms.  Keep their
        ;; Pango layout result in a small cache and return a fresh vector so a
        ;; caller cannot mutate the shared entry.
        (when (>= (hash-table-count nelisp-gui-pango--font-info-cache) 32)
          (clrhash nelisp-gui-pango--font-info-cache))
        (puthash key (nelisp-gui-pango--font-info-copy result)
                 nelisp-gui-pango--font-info-cache)
        result))))

(defun nelisp-gui-pango--face-font (face &optional frame character)
  "GNU `face-font' for the XCB frame; delegate elsewhere."
  (if (and (nelisp-gui-pango--gui-frame-p frame)
           (functionp nelisp-gui-pango--native-face-font))
      (if (eq face 'default)
          (progn
            ;; Preserve GNU's invalid-face condition while supplying the
            ;; realized Pango family and script-specific fallback name.
            (when (fboundp 'face-attribute)
              (face-attribute face :family frame t))
            (let* ((requested (and character
                                  (fboundp 'emacs-cc-fontset-1-family-for-char)
                                  (emacs-cc-fontset-1-family-for-char character frame)))
                   (family (if requested
                               (or (nelisp-gui-pango--fontconfig-family
                                    requested character) requested)
                             (or nelisp-gui-pango--realized-family
                                 nelisp-gui-pango-font))))
              (nelisp-gui-pango--xlfd-name
               family (or nelisp-gui-pango--realized-font-size
                          nelisp-gui-pango-font-size)
               nelisp-gui-pango--font-weight nelisp-gui-pango--font-style)))
        (or (funcall nelisp-gui-pango--native-face-font face frame character)
            (nelisp-gui-pango-font-name)))
    (funcall nelisp-gui-pango--native-face-font face frame character)))

(defun nelisp-gui-pango--font-info (name &optional frame)
  "Return GNU's font information from Pango for the XCB frame."
  (if (and (stringp name) (nelisp-gui-pango--gui-frame-p frame))
      (let* ((parsed (nelisp-gui-pango--font-parameter name))
             (family (car parsed))
             (pixel-size (or (and (eq (nth 2 parsed) 'pixel) (nth 1 parsed))
                             (and (eq (nth 2 parsed) 'point)
                                  (* (nth 1 parsed) (/ 4.0 3.0)))
                             nelisp-gui-pango--realized-font-size))
             (fields (and (string-prefix-p "-" name)
                          (split-string (substring name 1) "-" nil)))
             (weight-name (and fields (nth 2 fields)))
             (style-name (and fields (nth 3 fields)))
             (weight (nelisp-gui-pango--weight-value
                      (and weight-name (intern-soft weight-name))))
             (style (nelisp-gui-pango--style-value
                     (and style-name (intern-soft style-name))))
             (actual-family (and family
                                 (nelisp-gui-pango--fontconfig-family family))))
        (when actual-family
          (nelisp-gui-pango--font-info-vector
           name actual-family pixel-size
           (or weight nelisp-gui-pango--font-weight)
           (if style-name style nelisp-gui-pango--font-style))))
    (funcall nelisp-gui-pango--native-font-info name frame)))

(defun nelisp-gui-pango--font-get (font property)
  "Read PROPERTY from a Pango font entity or delegate to the Lisp provider."
  (if (and (vectorp font) (> (length font) 1)
           (eq (aref font 0) 'font-entity)
           (listp (aref font 1)))
      (plist-get (aref font 1) property)
    (funcall nelisp-gui-pango--native-font-get font property)))

(defun nelisp-gui-pango--find-font (font-spec &optional frame)
  "Find the Pango font matching FONT-SPEC on the XCB frame."
  (if (nelisp-gui-pango--gui-frame-p frame)
      (progn
        (unless (nelisp-gui-pango--font-spec-p font-spec)
          (signal 'wrong-type-argument (list 'font-spec font-spec)))
        (let* ((requested (or (nelisp-gui-pango--font-spec-property
                               font-spec :family)
                              nelisp-gui-pango--realized-family
                              nelisp-gui-pango-font))
               (families (nelisp-gui-pango--matching-families requested))
               (family (car families)))
          (when family
            (nelisp-gui-pango--font-entity
             family (nelisp-gui-pango--font-spec-size font-spec)
             (nelisp-gui-pango--weight-value
              (nelisp-gui-pango--font-spec-property font-spec :weight))
             (nelisp-gui-pango--style-value
              (nelisp-gui-pango--font-spec-property font-spec :slant))))))
    (funcall nelisp-gui-pango--native-find-font font-spec frame)))

(defun nelisp-gui-pango--take (list count)
  "Return at most COUNT entries from LIST."
  (if (and (integerp count) (>= count 0))
      (let ((tail list) (left count) result)
        (while (and tail (> left 0))
          (push (car tail) result)
          (setq tail (cdr tail) left (1- left)))
        (nreverse result))
    list))

(defun nelisp-gui-pango--list-fonts (font-spec &optional frame num prefer)
  "List Pango font entities matching FONT-SPEC on the XCB frame."
  (if (nelisp-gui-pango--gui-frame-p frame)
      (progn
        (unless (nelisp-gui-pango--font-spec-p font-spec)
          (signal 'wrong-type-argument (list 'font-spec font-spec)))
        (let* ((requested (nelisp-gui-pango--font-spec-property
                          font-spec :family))
               (families (nelisp-gui-pango--matching-families requested))
               (pixel-size (nelisp-gui-pango--font-spec-size font-spec))
               (weight (nelisp-gui-pango--weight-value
                        (nelisp-gui-pango--font-spec-property font-spec :weight)))
               (style (nelisp-gui-pango--style-value
                       (nelisp-gui-pango--font-spec-property font-spec :slant))))
          (nelisp-gui-pango--take
           (mapcar (lambda (family)
                     (nelisp-gui-pango--font-entity family pixel-size weight style))
                   families)
           num)))
    (funcall nelisp-gui-pango--native-list-fonts font-spec frame num prefer)))

(defun nelisp-gui-pango--x-list-fonts (pattern &optional face frame maximum width)
  "List Pango family names in XLFD form, filtered by PATTERN."
  (if (nelisp-gui-pango--gui-frame-p frame)
      (progn
        (unless (stringp pattern)
          (signal 'wrong-type-argument (list 'stringp pattern)))
        (let ((families (nelisp-gui-pango-font-family-list)) names)
          (ignore face)
          (dolist (family families)
            (let ((name (nelisp-gui-pango--xlfd-name
                         family (or nelisp-gui-pango--realized-font-size
                                    nelisp-gui-pango-font-size)
                         nelisp-gui-pango--font-weight
                         nelisp-gui-pango--font-style)))
              (when (nelisp-gui-pango--family-matches pattern name)
                (push name names))))
          (nelisp-gui-pango--take (nreverse names) maximum)))
    (funcall nelisp-gui-pango--native-x-list-fonts
             pattern face frame maximum width)))

(defun nelisp-gui-pango--x-family-fonts (&optional family frame)
  "List Pango font names for FAMILY on the XCB frame."
  (if (nelisp-gui-pango--gui-frame-p frame)
      (progn
        (when (and family (not (stringp family)))
          (signal 'wrong-type-argument (list 'stringp family)))
        (let (names)
          (dolist (candidate (nelisp-gui-pango--matching-families family t))
            (push (nelisp-gui-pango--xlfd-name
                   candidate (or nelisp-gui-pango--realized-font-size
                                 nelisp-gui-pango-font-size)
                   nelisp-gui-pango--font-weight nelisp-gui-pango--font-style)
                  names))
          (nreverse names)))
    (funcall nelisp-gui-pango--native-x-family-fonts family frame)))

(defun nelisp-gui-pango--fontset-list ()
  "Return the default and named fontsets available to the XCB frame."
  (let ((default (funcall nelisp-gui-pango--native-fontset-list))
        (named (and (boundp 'emacs-cc-fontset-1--named-fontsets)
                    (mapcar #'car emacs-cc-fontset-1--named-fontsets))))
    (append default
            (delq nil (mapcar (lambda (name)
                                (unless (member name default) name)) named)))))

(defun nelisp-gui-pango--query-fontset (pattern &optional regexpp)
  "Return a fontset name matching PATTERN on the XCB frame."
  (let ((matcher (if regexpp pattern (wildcard-to-regexp pattern))))
    (catch 'found
      (dolist (name (nelisp-gui-pango--fontset-list))
        (when (string-match-p matcher name) (throw 'found name)))
      nil)))

(defun nelisp-gui-pango--fontset-info (fontset &optional frame)
  "Return Pango-backed fontset details for FONTSET on FRAME."
  (if (nelisp-gui-pango--gui-frame-p frame)
      (let* ((name (emacs-cc-fontset-1--fontset-name fontset))
             (entry (emacs-cc-fontset-1--fontset-entry name)))
        (unless (or (equal name "fontset-default") entry)
          (error "Fontset ‘%s’ does not exist" name))
        (list :name name
              :default-font (nelisp-gui-pango-font-name)
              :families (nelisp-gui-pango-font-family-list)
              :rules (mapcar
                      (lambda (rule)
                        (let* ((selector (car rule)) (value (cdr rule))
                               (family (cond ((stringp value) value)
                                             ((and (consp value)
                                                   (eq (car value)
                                                       'emacs-cc-font-2--font-spec))
                                              (plist-get (cddr value) :family)))))
                          (cons selector
                                (and family
                                     (nelisp-gui-pango--fontconfig-family family)))))
                      (or (cdr entry)
                          (emacs-cc-fontset-1--frame-rules frame)))))
    (funcall nelisp-gui-pango--native-fontset-info fontset frame)))

(defvar nelisp-gui-pango--native-window-fringes nil)

(defun nelisp-gui-pango--window-fringes (&optional window)
  "GNU `window-fringes' for XCB windows: (LEFT RIGHT OUTSIDE PERSISTENT)."
  (let ((live (or window (selected-window))))
    (cond
     ((not (nelisp-gui-pango--gui-frame-p (window-frame live)))
      (funcall nelisp-gui-pango--native-window-fringes window))
     ((not emacs-window--any-decoration)
      ;; No window has settings of its own: the frame's widths.
      (list nelisp-gui-pango-left-fringe nelisp-gui-pango-right-fringe
            nil nil))
     (t
      (let ((geometry (nelisp-gui-pango--window-decorations
                       live (nelisp-gui-pango--current-frame)))
            (settings (emacs-window--fringe-settings live)))
        (list (plist-get geometry :left-fringe)
              (plist-get geometry :right-fringe)
              (nth 2 settings) (nth 3 settings)))))))

(defun nelisp-gui-pango--install-query (symbol function saved)
  "Install FUNCTION for SYMBOL while preserving its pre-GUI definition in SAVED."
  (unless (eq (symbol-function symbol) function)
    (unless (symbol-value saved)
      (set saved (symbol-function symbol)))
    (defalias symbol function)))

(defun nelisp-gui-pango-install-font-queries ()
  "Install Pango-backed font queries and font-change hooks for the XCB frame."
  (dolist (entry '((window-fringes nelisp-gui-pango--window-fringes
                    nelisp-gui-pango--native-window-fringes)
                   (face-font nelisp-gui-pango--face-font
                    nelisp-gui-pango--native-face-font)
                   (font-info nelisp-gui-pango--font-info
                    nelisp-gui-pango--native-font-info)
                   (find-font nelisp-gui-pango--find-font
                    nelisp-gui-pango--native-find-font)
                   (list-fonts nelisp-gui-pango--list-fonts
                    nelisp-gui-pango--native-list-fonts)
                   (x-list-fonts nelisp-gui-pango--x-list-fonts
                    nelisp-gui-pango--native-x-list-fonts)
                   (x-family-fonts nelisp-gui-pango--x-family-fonts
                    nelisp-gui-pango--native-x-family-fonts)
                   (fontset-info nelisp-gui-pango--fontset-info
                    nelisp-gui-pango--native-fontset-info)
                   (query-fontset nelisp-gui-pango--query-fontset
                    nelisp-gui-pango--native-query-fontset)
                   (fontset-list nelisp-gui-pango--fontset-list
                    nelisp-gui-pango--native-fontset-list)
                   (font-get nelisp-gui-pango--font-get
                    nelisp-gui-pango--native-font-get)))
    (when (and (fboundp (nth 0 entry))
               (fboundp (nth 1 entry)))
      (nelisp-gui-pango--install-query
       (nth 0 entry) (symbol-function (nth 1 entry)) (nth 2 entry))))
  ;; Face-cache invalidation is only needed once a GUI frame exists.
  (when (fboundp 'emacs-faces-ensure-invalidation-advice)
    (emacs-faces-ensure-invalidation-advice))
  (dolist (entry '((set-face-attribute . nelisp-gui-pango--face-font-changed)
                   (set-frame-font . nelisp-gui-pango--set-frame-font-changed)
                   (face-spec-recalc . nelisp-gui-pango--face-font-changed)
                   (custom-theme-set-faces . nelisp-gui-pango--theme-changed)
                   (enable-theme . nelisp-gui-pango--theme-changed)
                   (disable-theme . nelisp-gui-pango--theme-changed)
                   (emacs-frame-set-frame-parameter
                    . nelisp-gui-pango--frame-parameter-changed)
                   (emacs-frame-modify-frame-parameters
                    . nelisp-gui-pango--frame-parameters-changed)
                   (set-frame-parameter
                    . nelisp-gui-pango--public-frame-parameter-changed)
                   (modify-frame-parameters
                    . nelisp-gui-pango--public-frame-parameters-changed)))
    (when (fboundp (car entry))
      (unless (advice-member-p (cdr entry) (car entry))
        (advice-add (car entry) :after (cdr entry)))))
  (when (and (fboundp 'window-font-height)
             (not (advice-member-p #'nelisp-gui-pango--window-font-height-cached
                                   'window-font-height)))
    (advice-add 'window-font-height :around
                #'nelisp-gui-pango--window-font-height-cached))
  (when (and (fboundp 'set-frame-font)
             (not (advice-member-p
                   #'nelisp-gui-pango--set-frame-font-around 'set-frame-font)))
    (advice-add 'set-frame-font :around
                #'nelisp-gui-pango--set-frame-font-around)))

(defun nelisp-gui-pango--window-band (geometry)
  "Return (LEFT . RIGHT) pixels of a window's full width, scroll bar included."
  (let ((left (plist-get geometry :left))
        (right (plist-get geometry :right))
        (bar-x (plist-get geometry :scrollbar-x))
        (bar-width (or (plist-get geometry :scrollbar-width) 0)))
    (if (and bar-x (> bar-width 0))
        (cons (min left bar-x) (max right (+ bar-x bar-width)))
      (cons left right))))

(defun nelisp-gui-pango--echo-face-property-p (text property length)
  "Whether TEXT has a non-nil PROPERTY value before LENGTH."
  (or (and (> length 0) (get-text-property 0 property text))
      (let ((next (and (> length 0)
                       (next-single-property-change 0 property text length))))
        (and next (< next length) (get-text-property next property text)))))

(defun nelisp-gui-pango--echo-face-properties-p (text)
  "Whether TEXT has any `face' or `font-lock-face' values."
  (let ((length (length text)))
    (or (nelisp-gui-pango--echo-face-property-p text 'face length)
        (nelisp-gui-pango--echo-face-property-p text 'font-lock-face length))))

(defun nelisp-gui-pango--echo-rows (text columns &optional pixel-capacity)
  "Wrap TEXT into rows of COLUMNS display cells and PIXEL-CAPACITY."
  (let ((rows nil) (row "") (used 0) (pixel-used 0)
        (columns (max 1 columns))
        (index 0) (length (length text))
        (styled (nelisp-gui-pango--echo-face-properties-p text)))
    (while (< index length)
      (let* ((char (aref text index))
            (piece (if styled
                       (substring text index (1+ index))
                     (string char))))
      (if (= char ?\n)
          (setq rows (cons row rows) row "" used 0 pixel-used 0)
        (let* ((char-width (if (fboundp 'char-width)
                               (max 0 (or (char-width char) 1)) 1))
               (advance (if (= char ?\t) (- 8 (% used 8)) char-width))
               (measured (and pixel-capacity
                              (fboundp 'emacs-redisplay--measure-pixel-font)
                              (/= char ?\t)
                              (car-safe (emacs-redisplay--measure-pixel-font
                                         char 'default))))
               (pixel-advance (if (= char ?\t)
                                  (* advance nelisp-gui-pango-cell-width)
                                (if (= char-width 0) 0
                                  (or measured
                                      (* char-width
                                         nelisp-gui-pango-cell-width)))))
               (overflow (or (> (+ used advance) columns)
                             (and pixel-capacity
                                  (> (+ pixel-used pixel-advance)
                                     pixel-capacity))))
               (advance (if (and overflow (= char ?\t)) 8 advance))
               (pixel-advance (if (and overflow (= char ?\t))
                                  (* 8 nelisp-gui-pango-cell-width)
                                pixel-advance)))
          (when overflow
            (setq rows (cons row rows) row "" used 0 pixel-used 0))
          (setq row (concat row piece)
                used (+ used advance)
                pixel-used (+ pixel-used pixel-advance)))))
      (setq index (1+ index)))
    (nreverse (cons row rows))))

(defun nelisp-gui-pango--echo-display-rows
    (text columns height resize-p &optional pixel-capacity)
  "Return the visible echo rows for TEXT, honoring RESIZE-P."
  (let ((rows (cond
               ((equal text "") nil)
               (resize-p
                (nelisp-gui-pango--echo-rows text columns pixel-capacity))
               (t (list (truncate-string-to-width text columns))))))
    (last rows (max 1 height))))

(defun nelisp-gui-pango--echo-realized-face (face)
  "Realize echo FACE while retaining its raw background and box attributes."
  (let* ((realized (emacs-redisplay-realize-face face))
         (attributes (and (fboundp 'emacs-redisplay--face-resolve-spec)
                          (emacs-redisplay--face-resolve-spec face 0 nil)))
         (background (and attributes (plist-get attributes :background)))
         (box (and attributes (plist-get attributes :box))))
    (when (and background (not (eq background 'unspecified)))
      (setq realized
            (cons (cons :background background)
                  (assq-delete-all :background realized))))
    (when (and box (not (eq box 'unspecified)))
      (setq realized
            (cons (cons :box box) (assq-delete-all :box realized))))
    realized))

(defun nelisp-gui-pango--paint-echo-line (r line columns)
  "Paint LINE in R, preserving any `face' or `font-lock-face' runs."
  (let ((length (length line)))
    (if (nelisp-gui-pango--echo-face-properties-p line)
        (let ((position 0) (column 0))
          (while (< position length)
            (let* ((face (or (get-text-property position 'face line)
                             (get-text-property position 'font-lock-face line)))
                   (face-end (or (next-single-property-change
                                  position 'face line length)
                                 length))
                   (font-lock-end (or (next-single-property-change
                                       position 'font-lock-face line length)
                                      length))
                   (end (min face-end font-lock-end))
                   (text (substring-no-properties line position end))
                   (cells (string-width text)))
              (when (> cells 0)
                (nelisp-gui-pango-run
                 r text (and face (nelisp-gui-pango--echo-realized-face face))
                 column 0 cells))
              (setq column (+ column cells)
                    position end))))
      ;; Keep the common message path to one plain run with the same
      ;; no-property copy that was used before styled echo text was handled.
      (nelisp-gui-pango-run r (substring-no-properties line) nil 0 0 columns))))

(defun nelisp-gui-pango--paint-echo-area (r frame)
  "Paint the echo area text in FRAME's inactive minibuffer window.
GNU shows `message' output in the minibuffer window while no minibuffer
is active; the window list leaves that window out, so draw it here."
  (let ((mini (and (boundp 'emacs-minibuffer--window) emacs-minibuffer--window)))
    (when (and mini
               (not (and (boundp 'emacs-minibuffer--depth)
                         (> emacs-minibuffer--depth 0)))
               (boundp 'emacs-special-buffers-echo-message))
      (let* ((text (or emacs-special-buffers-echo-message ""))
             (geometry (nelisp-gui-pango--window-geometry mini frame))
             (top (plist-get geometry :top))
             (height (max nelisp-gui-pango-line-height
                          (- (plist-get geometry :bottom) top)))
             (columns (max 1 (/ (- (plist-get geometry :text-right)
                                   (plist-get geometry :text-left))
                                nelisp-gui-pango-cell-width)))
             (rows (let ((emacs-redisplay--pixel-cell-width
                          nelisp-gui-pango-cell-width))
                     (nelisp-gui-pango--echo-display-rows
                      text columns (emacs-window-window-height mini)
                      (and (boundp 'resize-mini-windows) resize-mini-windows)
                      (- (plist-get geometry :text-right)
                         (plist-get geometry :text-left))))))
        (nelisp-gui-pango--source
         r (or (nelisp-gui-pango--face-color 'default :background frame)
               (nelisp-gui-pango--configured-color
                'background-color nelisp-gui-pango-background
                nelisp-gui-pango--default-background)))
        (nelisp-gui-pango--rect r (plist-get geometry :text-left) top
                                (- (plist-get geometry :text-right)
                                   (plist-get geometry :text-left))
                                height)
        (nelisp-gui-xcb-fast-call "cairo_fill" [:void :pointer] (aref r 1))
        (let ((nelisp-gui-pango--row-inset (plist-get geometry :text-left)))
          (cl-loop for line in rows for row-index from 0 do
                   (let ((nelisp-gui-pango--body-y-offset
                          (+ top (* row-index nelisp-gui-pango-line-height))))
                     (nelisp-gui-pango--paint-echo-line r line columns))))))))

(defun nelisp-gui-pango--special-glyph-pixel-width (char)
  "Return CHAR's realized default-face advance, with a cell fallback."
  (let* ((emacs-redisplay--pixel-cell-width nelisp-gui-pango-cell-width)
         (metrics (and (fboundp 'emacs-redisplay--measure-pixel-font)
                       (emacs-redisplay--measure-pixel-font char 'default)))
         (advance (car-safe metrics)))
    (if (and (numberp advance) (> advance 0))
        advance
      nelisp-gui-pango-cell-width)))

(defun nelisp-gui-pango--continuation-width (truncate-p no-special-glyphs)
  "Return the reserved continuation width for the current fringe setup."
  (and (= nelisp-gui-pango-right-fringe 0)
       (not truncate-p) (not no-special-glyphs)
       (max (nelisp-gui-pango--special-glyph-pixel-width ?\\)
            (nelisp-gui-pango--special-glyph-pixel-width ?/))))

(defun nelisp-gui-pango--pixel-row-capacity
    (pixel-width truncate-p no-special-glyphs &optional buffer)
  "Return usable text pixels matching Pango's row continuation reserve.
The line numbers of BUFFER take their columns from the row."
  (max 1 (- pixel-width
            (if buffer
                (* (emacs-redisplay--line-number-columns buffer)
                   nelisp-gui-pango-cell-width)
              0)
            (or (nelisp-gui-pango--continuation-width
                 truncate-p no-special-glyphs)
                0))))

(defun nelisp-gui-pango--pixel-truncation-marker-p (glyph)
  "Return non-nil only for a measured synthetic marker from hidden-fringe rows."
  (and glyph
       (emacs-redisplay-glyph-synthetic glyph)
       (eq (emacs-redisplay-glyph-face glyph) 'default)
       (= (emacs-redisplay-glyph-char glyph) ?$)
       (numberp (emacs-redisplay-glyph-pixel-advance glyph))
       (> (emacs-redisplay-glyph-pixel-advance glyph) 0)))

(defun nelisp-gui-pango--truncation-indicator-side
    (row indicator-map left-fringe right-fringe)
  "Return ROW's physical truncation fringe after logical flag mapping."
  (let* ((mapping (assq 'truncation indicator-map))
         (reversed (eq (emacs-redisplay-glyph-row-direction row) 'right-to-left))
         (left-p (or (and (not reversed)
                          (emacs-redisplay-glyph-row-left-truncated-p row))
                     (and reversed
                          (emacs-redisplay-glyph-row-right-truncated-p row))))
         (right-p (or (and (not reversed)
                           (emacs-redisplay-glyph-row-right-truncated-p row))
                      (and reversed
                           (emacs-redisplay-glyph-row-left-truncated-p row)))))
    (delq nil
          (list (and (> left-fringe 0)
                     left-p
                     mapping (eq (nth 1 mapping) 'left-arrow)
                     'left)
                (and (> right-fringe 0)
                     right-p
                     mapping (eq (nth 2 mapping) 'right-arrow)
                     'right)))))

(defun nelisp-gui-pango--ensure-cells (r)
  "Materialize pending hit-map rows only when a pixel consumer requests them."
  (when nelisp-gui-pango--rows-shifted
    (setq nelisp-gui-pango--rows-shifted nil)
    (emacs-window-builtins--shift-hit-rows r))
  (when nelisp-gui-pango--cells-dirty
    (let (cell-rows)
      (dolist (w (emacs-window-window-list))
        (let ((cache (cdr (assq (emacs-window-id w) (aref r 8)))))
          (dotimes (i (length cache))
            (let* ((entry (aref cache i)) (pending (and entry (aref entry 3))))
              (when pending
                (let* ((row (nth 0 pending)) (edges (nth 1 pending))
                       (glyphs (emacs-redisplay-glyph-row-glyphs row))
                       (used (emacs-redisplay-glyph-row-used row))
                       (delta (or (nth 5 pending)
                                  (emacs-redisplay-glyph-row-pos-delta row)))
                       (start (emacs-redisplay-glyph-row-start-pos row))
                       (frame (nelisp-gui-pango--current-frame))
                       (geometry (nelisp-gui-pango--window-geometry w frame))
                       (text-left (plist-get geometry :text-left))
                       (text-right (plist-get geometry :text-right))
                       (y (or (nth 3 pending)
                              (emacs-frame-pixels-body-y (+ (nth 1 edges) i))))
                       (row-height (or (nth 4 pending)
                                       (emacs-redisplay-glyph-row-pixel-height row)
                                       nelisp-gui-pango-line-height))
                       (col 0) cells (text-count 0))
                  (while (< col used)
                    (let* ((g (aref glyphs col))
                           (advance (if g (max 1 (emacs-redisplay-glyph-width g)) 1))
                           (pixel-offset
                            (if (fboundp 'emacs-redisplay-glyph-row-pixel-offset)
                                (emacs-redisplay-glyph-row-pixel-offset
                                 row col nelisp-gui-pango-cell-width)
                              (* col nelisp-gui-pango-cell-width)))
                           (pixel-width
                            (or (and g (fboundp 'emacs-redisplay-glyph-pixel-advance)
                                     (emacs-redisplay-glyph-pixel-advance g))
                                (* advance nelisp-gui-pango-cell-width)))
                           (pos (and g (emacs-redisplay-glyph-buf-pos g)))
                           (x (+ text-left pixel-offset)))
                      (when pos (setq text-count (1+ text-count)))
                      (when (and pos (>= x text-left)
                                 (<= (+ x pixel-width) text-right))
                        (push (list w (+ pos delta) x y pixel-width
                                    row-height col i (nelisp-gui-pango-glyph-text g)
                                    (- (+ pos delta) start)) cells))
                      (setq col (+ col advance))))
                  (aset entry 1 (nreverse cells)) (aset entry 3 nil)
                  (let ((metadata (and start
                                       (list w start y
                                             row-height i used
                                             text-left text-right
                                             (= text-count 0))))
                        (kept nil))
                    (dolist (old-row nelisp-gui-pango--rows)
                      (unless (and (eq (nth 0 old-row) w) (= (nth 4 old-row) i))
                        (push old-row kept)))
                    (setq nelisp-gui-pango--rows
                          (if metadata (cons metadata (nreverse kept))
                            (nreverse kept))))))
              (when (and entry (aref entry 1)) (push (aref entry 1) cell-rows))))))
      (setq nelisp-gui-pango--cells (apply #'append (nreverse cell-rows))
            nelisp-gui-pango--cells-dirty nil)))
  nelisp-gui-pango--cells)

(defun nelisp-gui-pango--ensure-rows (r)
  "Return retained visual row metadata, including rows without glyphs."
  (nelisp-gui-pango--ensure-cells r)
  (let ((windows (emacs-window-window-list)) rows)
    (dolist (row nelisp-gui-pango--rows)
      (when (memq (nth 0 row) windows) (push row rows)))
    (setq nelisp-gui-pango--rows (nreverse rows))))

(defun nelisp-gui-pango--redisplay-window-matrix (handle window)
  "Redisplay WINDOW and always return its glyph matrix.
A redisplay request can be suppressed while a GUI frame is being initialized;
painting still needs a valid, empty matrix rather than passing nil to a slot
accessor."
  (let ((emacs-redisplay--xcb-paint-overlay-layer t))
    (or (emacs-redisplay-redisplay-window handle window)
        (emacs-redisplay--ensure-matrix handle window))))

(defun nelisp-gui-pango--refresh-window-matrix (window)
  "Refresh WINDOW's matrix with the same pixel context as the painter."
  (let* ((handle nelisp-gui-frontend--redisplay)
         (frame (nelisp-gui-pango--current-frame))
         (buffer (emacs-window-window-buffer window))
         (geometry (nelisp-gui-pango--window-geometry window frame))
         (truncate-p (nelisp-gui-pango--window-truncate-lines-p window buffer))
         (nelisp-gui-pango--frame-fringes
          (or nelisp-gui-pango--frame-fringes
          (cons nelisp-gui-pango-left-fringe
          nelisp-gui-pango-right-fringe)))
         (nelisp-gui-pango-left-fringe
          (plist-get geometry :left-fringe))
         (nelisp-gui-pango-right-fringe
          (plist-get geometry :right-fringe))
         (no-special-glyphs
          (and (fboundp 'emacs-frame-frame-parameter)
               (emacs-frame-frame-parameter frame 'no-special-glyphs)))
         (text-width (- (plist-get geometry :text-right)
                        (plist-get geometry :text-left)))
         (truncation-width
          (and (or (= nelisp-gui-pango-left-fringe 0)
                   (= nelisp-gui-pango-right-fringe 0))
               truncate-p (not no-special-glyphs)
               (nelisp-gui-pango--special-glyph-pixel-width ?$)))
         (pixel-row-capacity
          (nelisp-gui-pango--pixel-row-capacity
           text-width truncate-p no-special-glyphs
           (emacs-window-window-buffer window))))
    (when handle
      (let ((emacs-redisplay--pixel-cell-width nelisp-gui-pango-cell-width)
            (emacs-redisplay--pixel-row-capacity pixel-row-capacity)
            (emacs-redisplay--pixel-truncation-width truncation-width)
            (emacs-redisplay--pixel-left-fringe-hidden
             (= nelisp-gui-pango-left-fringe 0))
            (emacs-redisplay--pixel-right-fringe-hidden
             (= nelisp-gui-pango-right-fringe 0))
            (emacs-redisplay--pixel-truncation-glyph
             (and truncate-p t)))
        (nelisp-gui-pango--redisplay-window-matrix handle window)))))

(defun nelisp-gui-pango--consume-matrix-damage (matrix)
  "Clear MATRIX row damage after the XCB painter has reconciled every row."
  (let ((dirty (and matrix (emacs-redisplay-glyph-matrix-dirty-set matrix))))
    (when (and (or (vectorp dirty) (bool-vector-p dirty))
               (> (length dirty) 0))
      (dotimes (row (length dirty))
        (when (aref dirty row) (aset dirty row nil))))))

(defun nelisp-gui-pango--set-window-text-pixel-inset (window inset)
  "Store WINDOW's text pixel inset only when it differs from INSET."
  (unless (equal (emacs-window-window-parameter window 'text-pixel-inset) inset)
    (emacs-window-set-window-parameter window 'text-pixel-inset inset)))

(defconst nelisp-gui-pango--scrollbar-pixel-tolerance 0.25
  "Largest slider end movement, in device pixels, left unconfigured.")

(defun nelisp-gui-pango--scrollbar-slider-fractions (bounds)
  "Return slider top and bottom fractions for scrollbar BOUNDS.
This mirrors the adjustment values `nelisp-gui-scrollbar--configure' sends."
  (let* ((minimum (nth 0 bounds)) (maximum (nth 1 bounds))
         (start (nth 2 bounds)) (end (nth 3 bounds))
         (upper (max 1 (- maximum minimum)))
         (page (max 1 (min upper (- end start))))
         (value (max 0 (min (- upper page) (- start minimum)))))
    (cons (/ (float value) upper) (/ (float (+ value page)) upper))))

(defun nelisp-gui-pango--scrollbar-configured-p (window-id bounds)
  "Whether WINDOW-ID's widget already shows BOUNDS' slider pixels.
Compare with the range the widget was last configured for, so small edits
cannot accumulate into a stale slider.  Nil when no widget is configured."
  (let* ((state (and (boundp 'nelisp-gui-scrollbar--widgets)
                     (gethash window-id nelisp-gui-scrollbar--widgets)))
         (model (and (vectorp state) (> (length state) 7) (aref state 6)))
         (height (and model (aref state 5)))
         (scale (and model (aref state 4))))
    (and (consp model) (numberp height) (numberp scale) (consp bounds)
         (let ((then (nelisp-gui-pango--scrollbar-slider-fractions model))
               (now (nelisp-gui-pango--scrollbar-slider-fractions bounds))
               (pixels (* height scale)))
           (and (< (* pixels (abs (- (car now) (car then))))
                   nelisp-gui-pango--scrollbar-pixel-tolerance)
                (< (* pixels (abs (- (cdr now) (cdr then))))
                   nelisp-gui-pango--scrollbar-pixel-tolerance))))))

(defun nelisp-gui-pango--scrollbar-range-pixel-stable-p (current previous)
  "Whether CURRENT scrollbar ranges leave every configured slider in place.
A window without a configured widget is stable only when its range is
unchanged from PREVIOUS."
  (and (listp current) previous (= (length current) (length previous))
       (cl-every
        (lambda (current-range old)
          (and (equal (car current-range) (car old))
               (equal (nth 2 current-range) (nth 2 old))
               (or (equal (nth 1 current-range) (nth 1 old))
                   (nelisp-gui-pango--scrollbar-configured-p
                    (car current-range) (nth 1 current-range)))))
        current previous)))

(defun nelisp-gui-pango--retained-scrollbar-p (window frame)
  "Whether a retained paint of WINDOW may leave FRAME's scrollbar as is."
  (or (not (fboundp 'nelisp-gui-scrollbar--enabled-p))
      (not (nelisp-gui-scrollbar--enabled-p frame))
      (nelisp-gui-pango--scrollbar-configured-p
       (emacs-window-id window) (nelisp-gui-scrollbar--bounds window))))

(defun nelisp-gui-pango--dirty-set-empty-p (dirty)
  "Whether DIRTY has no rows marked for repaint."
  (let ((index 0) (empty t))
    (while (and empty (or (vectorp dirty) (bool-vector-p dirty))
                (< index (length dirty)))
      (when (aref dirty index) (setq empty nil))
      (setq index (1+ index)))
    empty))

(defun nelisp-gui-pango--cursor-state-equal-p (old new)
  "Whether OLD and NEW name the same selected window cursor cell and shape."
  (or (and (null old) (null new))
      (and old new (eq (car old) (car new))
           (= (cadr old) (cadr new))
           (equal (nth 2 old) (nth 2 new))
           (equal (nth 4 old) (nth 4 new)))))

(defun nelisp-gui-pango--skip-unchanged-rows-p
    (full _cache-rebuilt cached-window saved-fingerprint current-fingerprint dirty
          cursor-changed cache-height matrix-height)
  "Whether a clean matrix can skip its full painted-row walk."
  (and (not full) cached-window saved-fingerprint
       (equal saved-fingerprint current-fingerprint)
       (nelisp-gui-pango--dirty-set-empty-p dirty)
       (not cursor-changed)
       (>= cache-height matrix-height)))

(defun nelisp-gui-pango--cursor-only-row-scan-p
    (full saved-fingerprint current-fingerprint dirty cursor-changed cache height)
  "Whether a cursor-only update can inspect only damaged and cursor rows."
  (and (not full) saved-fingerprint current-fingerprint cursor-changed
       (fboundp 'emacs-redisplay--cursor-only-inputs-equal-p)
       (emacs-redisplay--cursor-only-inputs-equal-p
        saved-fingerprint current-fingerprint)
       (or (null dirty)
           (and (or (vectorp dirty) (bool-vector-p dirty))
                (>= (length dirty) height)))
       (vectorp cache) (>= (length cache) height)
       (let ((row 0) (complete t))
         (while (and complete (< row height))
           (unless (aref cache row) (setq complete nil))
           (setq row (1+ row)))
         complete)))

(defun nelisp-gui-pango--point-only-matrix-change-p
    (full saved-fingerprint current-fingerprint dirty height)
  "Whether matrix inputs are unchanged except for point and cursor metadata."
  (and (not full) saved-fingerprint current-fingerprint
       (fboundp 'emacs-redisplay--cursor-only-inputs-equal-p)
       (emacs-redisplay--cursor-only-inputs-equal-p
        saved-fingerprint current-fingerprint)
       (or (null dirty)
           (and (or (vectorp dirty) (bool-vector-p dirty))
                (>= (length dirty) height)))))

(defun nelisp-gui-pango--cursor-number-only-fast-path-p
    (full saved-fingerprint current-fingerprint dirty height _cursor-changed
          number-mode cursor rows _cache &optional popup dropdown tooltip line-cache)
  "Whether cursor movement can repaint number cells and status rows.
Echo and scrollbar damage are repainted independently after the row loop, so
they do not block this path.  POPUP, DROPDOWN, and TOOLTIP may overlap rows and
must continue through the general painter."
  (and number-mode cursor
       (not (nelisp-gui-pango--dirty-set-empty-p dirty))
       (nelisp-gui-pango--point-only-matrix-change-p
        full saved-fingerprint current-fingerprint dirty height)
       (nelisp-gui-pango--cursor-number-compatible-damage-only-p
        rows line-cache dirty height)
       (not popup) (not dropdown) (not tooltip)))

(defun nelisp-gui-pango--cursor-number-compatible-damage-only-p
    (rows line-cache dirty height)
  "Whether dirty rows are numbered rows or mode/header status rows.
The caller repaints numbered gutters in the fast painter and status rows in the
normal row painter.  Other rows need the general window paint."
  (let ((index 0)
        (safe (and (vectorp rows) (>= (length rows) height)
                   (vectorp line-cache) (>= (length line-cache) height)
                   (or (vectorp dirty) (bool-vector-p dirty))
                   (>= (length dirty) height))))
    (while (and safe (< index height))
      (when (aref dirty index)
        (let* ((row (aref rows index))
               (row-input (aref line-cache index))
               (row-kind (if (consp row-input) (car row-input) row-input))
               (columns (and (emacs-redisplay-glyph-row-p row)
                             (emacs-redisplay-glyph-row-number-columns row))))
          (unless (or (and (integerp columns) (> columns 0))
                      (and (emacs-redisplay-glyph-row-p row)
                           (memq row-kind '(:mode :tab :header)))
                      ;; Empty matrix capacity can retain a dirty bit after a
                      ;; bounded splice, but contains no text or gutter to lay
                      ;; out.  The cursor number painter already skips it.
                      (and (emacs-redisplay-glyph-row-p row)
                           (null row-input)
                           (zerop (emacs-redisplay-glyph-row-used row))))
            (setq safe nil))))
      (setq index (1+ index)))
    safe))

(defun nelisp-gui-pango--clear-cursor-number-damage
    (rows line-cache dirty height)
  "Consume numbered and empty-row damage handled by the cursor number painter."
  (when (and (vectorp rows) (>= (length rows) height)
             (vectorp line-cache) (>= (length line-cache) height)
             (or (vectorp dirty) (bool-vector-p dirty))
             (>= (length dirty) height))
    (let ((index 0))
      (while (< index height)
        (when (aref dirty index)
          (let ((row (aref rows index)))
            (when (and (emacs-redisplay-glyph-row-p row)
                       (or (and (> (emacs-redisplay-glyph-row-number-columns row) 0)
                                (not (emacs-redisplay-glyph-row-continuation-p row)))
                           (and (null (aref line-cache index))
                                (zerop (emacs-redisplay-glyph-row-used row))
                                (zerop (emacs-redisplay-glyph-row-number-columns row))
                                (null (emacs-redisplay-glyph-row-start-pos row))
                                (null (emacs-redisplay-glyph-row-end-pos row)))))
              (aset dirty index nil))))
        (setq index (1+ index))))))

(defun nelisp-gui-pango--numbered-damage-only-p (rows dirty height)
  "Whether every dirty row in ROWS has a line-number gutter.
The gutter painter does not repaint mode/header rows, so those rows must stay
on the general row path when their content changes."
  (let ((index 0) (safe (and (vectorp rows) (>= (length rows) height))))
    (while (and safe (< index height))
      (when (and (or (vectorp dirty) (bool-vector-p dirty))
                 (< index (length dirty)) (aref dirty index))
        (let ((row (aref rows index)))
          (unless (and (emacs-redisplay-glyph-row-p row)
                       (> (emacs-redisplay-glyph-row-number-columns row) 0))
            (setq safe nil))))
      (setq index (1+ index)))
    safe))

(defun nelisp-gui-pango--window-row-cache (r window-id height)
  "Return [CACHE REBUILT] for WINDOW-ID with matrix HEIGHT rows.
Discard stale row layouts when a cached window changes height."
  (let* ((entry (assq window-id (aref r 8)))
         (cache (and entry (cdr entry))))
    (cond
     ;; A retained cache can be taller than the current matrix (for example
     ;; after folded text changes the number of produced rows).  Keep its
     ;; prefix and capacity; row-level keys still decide which rows repaint.
     ((and (vectorp cache) (>= (length cache) height))
      (vector cache nil))
     ;; Grow while retaining valid rows.  New slots are nil, so their rows are
     ;; painted by the normal per-row damage check.
     ((vectorp cache)
      (setq cache (vconcat cache (make-vector (- height (length cache)) nil)))
      (setcdr entry cache)
      (vector cache t))
     (t
      (when cache
        (nelisp-gui-pango--clear-layouts r))
      (setq cache (make-vector height nil))
      (if entry
          (setcdr entry cache)
        (aset r 8 (cons (cons window-id cache) (aref r 8))))
      (vector cache t)))))

(defun nelisp-gui-pango--reuse-scene-p
    (previous windows force-paint paint-needed)
  "Whether PREVIOUS scene can be reused for idle WINDOWS without repaint."
  (and previous (not force-paint) (not paint-needed)
       (equal windows (mapcar #'car (car (car previous))))))

(defun nelisp-gui-pango--paint-child-frame-border (r frame)
  "Paint FRAME's internal border into renderer R."
  (let* ((border (nelisp-gui-pango--frame-internal-border-width frame))
         (width (emacs-frame-frame-pixel-width frame))
         (height (emacs-frame-frame-pixel-height frame))
         (edge (min border (/ (min width height) 2)))
         (color (or (nelisp-gui-pango--face-color
                     'child-frame-border :background frame)
                    (nelisp-gui-pango--configured-color
                     'background-color nelisp-gui-pango-background
                     nelisp-gui-pango--default-background))))
    (when (and (> edge 0) color)
      (nelisp-gui-pango--source r color)
      (nelisp-gui-pango--rect r 0 0 width edge)
      (nelisp-gui-pango--rect r 0 (- height edge) width edge)
      (nelisp-gui-pango--rect r 0 edge edge (max 0 (- height (* 2 edge))))
      (nelisp-gui-pango--rect r (- width edge) edge edge
                              (max 0 (- height (* 2 edge))))
      (nelisp-gui-xcb-call "cairo_fill" [:void :pointer] (aref r 1)))))

(defun nelisp-gui-pango--cursor-cell-restorable-p (row-input row)
  "Whether ROW has a plain text cell, independent of fringe decorations."
  (and row-input
       (not (memq (car-safe row-input) '(:tab :header :mode)))
       (not (emacs-redisplay-glyph-row-continuation-p row))
       (not (emacs-redisplay-glyph-row-left-truncated-p row))
       (not (emacs-redisplay-glyph-row-right-truncated-p row))))

(defun nelisp-gui-pango--text-bottom (inputs body-top row-height)
  "Return the bottom of the text clip before the anchored mode line."
  (+ body-top
     (* row-height
        (- (length inputs) (if (eq (car-safe (aref inputs (1- (length inputs)))) :mode)
                               1 0)))))

(defun nelisp-gui-pango--tab-only-row-offsets-p (matrix)
  "Whether MATRIX's pixel row offsets come only from a taller tab line.
Row 0 holds the tab line, every later text row carries the same offset,
and a trailing mode line has none."
  (let ((offsets (emacs-redisplay-glyph-matrix-pixel-row-offsets matrix))
        (inputs (emacs-redisplay-glyph-matrix-line-cache matrix)))
    (or (null offsets)
        (and inputs (> (length offsets) 1)
             (= (length offsets) (length inputs))
             (eq (car-safe (aref inputs 0)) :tab)
             (eql (aref offsets 0) 0)
             (let ((shift (aref offsets 1)) (ok (integerp (aref offsets 1))))
               (dotimes (i (1- (length offsets)))
                 (let ((index (1+ i)))
                   (unless (eql (aref offsets index)
                                (if (eq (car-safe (aref inputs index)) :mode) 0 shift))
                     (setq ok nil))))
               ok)))))

(defun nelisp-gui-pango--draw-cursor (r new-cursor window-scene frame &optional top)
  "Draw NEW-CURSOR at its position in WINDOW-SCENE.
TOP is the pixel top of the cursor's grid row when the caller knows it."
  (let* ((cursor (nth 2 new-cursor))
      (m (nth 3 new-cursor))
      (shape (nth 4 new-cursor))
      (mode (car shape))
      (thickness (cadr shape))
      (cursor-row (aref (emacs-redisplay-glyph-matrix-rows m)
                        (car cursor)))
      (cursor-column (cdr cursor))
      (cursor-glyphs (emacs-redisplay-glyph-row-glyphs cursor-row))
      (cursor-used (emacs-redisplay-glyph-row-used cursor-row))
      (cursor-glyph
       (and (integerp cursor-column) (<= 0 cursor-column)
            (< cursor-column cursor-used)
            (< cursor-column (length cursor-glyphs))
            (aref cursor-glyphs cursor-column)))
      (cursor-char (and cursor-glyph
                        (emacs-redisplay-glyph-char cursor-glyph)))
      (cjk-cursor
       (and (integerp cursor-char) (>= cursor-char #x2e80)
            (emacs-redisplay--cjk-character-p cursor-char)))
      (edges (nth 1 window-scene))
      (geometry (nth 2 window-scene))
      (x (+ (plist-get geometry :text-left)
            (if (fboundp 'emacs-redisplay-glyph-row-pixel-offset)
                (emacs-redisplay-glyph-row-pixel-offset
                 cursor-row (cdr cursor) nelisp-gui-pango-cell-width)
              (* (cdr cursor) nelisp-gui-pango-cell-width))))
      (y (+ (or top
                (emacs-frame-pixels-body-y
                 (+ (nth 1 edges) (car cursor)) frame))
            (or (and (emacs-redisplay-glyph-matrix-pixel-row-offsets m)
                     (aref (emacs-redisplay-glyph-matrix-pixel-row-offsets m)
                           (car cursor))) 0)))
      (cell-height (or (emacs-redisplay-glyph-row-pixel-height cursor-row)
                       nelisp-gui-pango-line-height))
      (image (let ((display (and cursor-glyph
                                 (emacs-redisplay-glyph-display-spec
                                  cursor-glyph))))
               (and (eq (car-safe display) 'image) display)))
      (cell-width (if (or cjk-cursor image)
                      (or (emacs-redisplay-glyph-pixel-advance cursor-glyph)
                          nelisp-gui-pango-cell-width)
                    nelisp-gui-pango-cell-width)))
  (setq nelisp-gui-pango--cursor-image
        (and image (eq mode 'box) (list image x y cell-width cell-height)))
  (when (and image (eq mode 'box))
    (nelisp-gui-pango--draw-image-cursor
     r image x y cell-width cell-height
     (nelisp-gui-pango--image-box
      image x y (nelisp-gui-pango--row-baseline cursor-row)))
    (setq mode 'none))
  (unless (eq mode 'none)
    (nelisp-gui-pango--source
     r (nelisp-gui-pango--configured-color
        'cursor-color nelisp-gui-pango-cursor-color
        nelisp-gui-pango--default-cursor-color))
    (nelisp-gui-xcb-fast-call "cairo_new_path" [:void :pointer] (aref r 1))
    (pcase mode
      ('box
       ;; GNU fills a focused block cursor and draws the character in the
       ;; background color on it.
       (nelisp-gui-pango--rect r x y cell-width cell-height)
       (nelisp-gui-xcb-fast-call "cairo_fill" [:void :pointer] (aref r 1))
       (when (and (integerp cursor-char) (> cursor-char ?\s))
         ;; The row's own text painter draws the character, in the
         ;; background color on the cursor color.
         (let ((nelisp-gui-pango--row-y-offset
                (- y nelisp-gui-pango--body-y-offset))
               (nelisp-gui-pango--current-row-height cell-height)
               (nelisp-gui-pango--row-cleared nil))
           (nelisp-gui-pango-run
            r (char-to-string cursor-char)
            (append
             (list (cons :foreground
                         (cons 'rgb (nelisp-gui-pango--configured-color
                                     'background-color nelisp-gui-pango-background
                                     nelisp-gui-pango--default-background)))
                   (cons :background
                         (cons 'rgb (nelisp-gui-pango--configured-color
                                     'cursor-color nelisp-gui-pango-cursor-color
                                     nelisp-gui-pango--default-cursor-color))))
             (emacs-redisplay-glyph-realized-face cursor-glyph))
            0 0 1 (- x nelisp-gui-pango--row-inset) cell-width
            (emacs-redisplay-glyph-pixel-family cursor-glyph)
            (emacs-redisplay-glyph-pixel-size cursor-glyph)))))
      ('hollow
       (nelisp-gui-pango--frame-rect r x y cell-width cell-height))
      ('bar
       (nelisp-gui-pango--rect r x y (min cell-width thickness) cell-height))
      ('hbar
       (nelisp-gui-pango--rect r x (+ y (max 0 (- cell-height thickness)))
                               cell-width (min cell-height thickness))))
    (nelisp-gui-xcb-fast-call "cairo_fill" [:void :pointer] (aref r 1))))
)

(defun nelisp-gui-pango--paint-retained-text-row
    (renderer row input overlay-spans row-index edges geometry body-top row-height
              &optional text-bottom)
  "Repaint text in one unchanged row slot, leaving fringe pixels intact.
With TEXT-BOTTOM, a row of its own height is cut off there like a full paint."
  (let* ((text-left (plist-get geometry :text-left))
         (text-right (plist-get geometry :text-right))
         (top (+ body-top (* row-index row-height)
                 (or nelisp-gui-pango--row-y-offset 0)))
         ;; A row of its own height is cleared and drawn at that height.
         (own (or (emacs-redisplay-glyph-row-pixel-height row) row-height))
         (height (if text-bottom (max 0 (min own (- text-bottom top))) own))
         (nelisp-gui-pango--current-row-height height)
         (nelisp-gui-pango--row-input input)
         (nelisp-gui-pango--row-inset (plist-get geometry :grid-origin))
         (nelisp-gui-pango--row-pos-delta (emacs-redisplay-glyph-row-pos-delta row))
         (nelisp-gui-pango--row-paint-overlays overlay-spans)
         ;; Runs in a row cut off at the text bottom clip themselves.
         (nelisp-gui-pango--row-cleared (>= height own)))
    (when (> height 0)
      (nelisp-gui-pango--source renderer (cdr nelisp-gui-pango--paint-colors))
      (nelisp-gui-pango--rect renderer text-left top (- text-right text-left) height)
      (nelisp-gui-xcb-fast-call "cairo_fill" [:void :pointer] (aref renderer 1))
      (nelisp-gui-pango-row renderer row (nth 0 edges) (+ row-index (nth 1 edges))
                            (emacs-redisplay-glyph-row-used row)))))

(defun nelisp-gui-pango--paint-retained-mode-line
    (renderer row edges geometry index top row-height)
  "Repaint the mode line on its retained row, using digit damage when possible."
  (let* ((band (nelisp-gui-pango--window-band geometry))
         (left (car edges))
         (grid-row (+ (nth 1 edges) index))
         (nelisp-gui-pango--row-input nil)
         (nelisp-gui-pango--box-span band)
         (nelisp-gui-pango--row-inset
          (- (car band) (* left nelisp-gui-pango-cell-width)))
         (damage (emacs-redisplay-glyph-row-mode-line-damage row)))
    (if damage
        (nelisp-gui-pango--paint-mode-line-cells renderer row damage left grid-row
                                                row-height nil)
      (let* ((color (nelisp-gui-pango--color
                     (cdr (assq :background (emacs-redisplay-realize-face 'mode-line)))
                     (cdr nelisp-gui-pango--paint-colors)))
             (nelisp-gui-pango--current-row-height row-height)
             (nelisp-gui-pango--mode-line-run t))
        (let ((left (plist-get geometry :left))
              (right (plist-get geometry :right)))
          (nelisp-gui-pango--source renderer (cdr nelisp-gui-pango--paint-colors))
          (nelisp-gui-pango--rect renderer left top (- right left) row-height)
          (nelisp-gui-xcb-fast-call "cairo_fill" [:void :pointer] (aref renderer 1)))
        (nelisp-gui-pango--source renderer color)
        (nelisp-gui-pango--rect renderer (car band) top (- (cdr band) (car band)) row-height)
        (nelisp-gui-xcb-fast-call "cairo_fill" [:void :pointer] (aref renderer 1))
        (nelisp-gui-pango-row renderer row left grid-row
                             (emacs-redisplay-glyph-row-used row))))
    (nelisp-gui-pango--mode-line-hover renderer row (car band) top)
    (emacs-redisplay--set-mode-line-row-damage row nil)))

(defun nelisp-gui-pango--retained-damage-supported-p
    (rows inputs dirty numbered overlay-rows visible-fringes)
  "Whether DIRTY contains only status, numbered gutter, or paint overlay damage."
  (let ((index 0) (supported t))
    (while (and supported (< index (length dirty)))
      (when (aref dirty index)
        (let* ((row (aref rows index)) (input (aref inputs index)))
          (setq supported
                (or (eq (car-safe input) :mode)
                    (and numbered (> (emacs-redisplay-glyph-row-number-columns row) 0)
                         (not (emacs-redisplay-glyph-row-continuation-p row)))
                    (and (not numbered)
                         (or (and visible-fringes (memq index overlay-rows))
                             (nelisp-gui-pango--cursor-cell-restorable-p input row)))))))
      (setq index (1+ index)))
    supported))

;; The first key after a `message' clears the echo area.  Keep that key on
;; the retained paths: repaint the inactive minibuffer window there instead
;; of falling back to a full frame paint.  Any other echo change (a new
;; message, which may resize the minibuffer window) still falls back.
(defun nelisp-gui-pango--retained-echo-state ()
  "Return the echo state that `nelisp-gui-pango--paint-frame' records."
  (list (and (boundp 'emacs-special-buffers-echo-message)
             emacs-special-buffers-echo-message)
        (and (boundp 'emacs-minibuffer--depth) emacs-minibuffer--depth)))

(defun nelisp-gui-pango--retained-echo-p (previous)
  "Return non-nil when a retained path can reconcile the echo area.
PREVIOUS is the renderer's retained state."
  (let ((message (bound-and-true-p emacs-special-buffers-echo-message)))
    (or (equal (car (nth 3 previous)) message)
        (and (or (null message) (equal message ""))
             (equal (cadr (nth 3 previous))
                    (cadr (nelisp-gui-pango--retained-echo-state)))
             ;; A higher mini-window shrinks with the text.
             (bound-and-true-p emacs-minibuffer--window)
             (= 1 (emacs-window-total-lines emacs-minibuffer--window))))))

(defun nelisp-gui-pango--retained-echo-clear (r previous frame)
  "Repaint FRAME's echo area on R when it changed since PREVIOUS."
  (let ((state (nelisp-gui-pango--retained-echo-state)))
    (unless (equal (car (nth 3 previous)) (car state))
      (nelisp-gui-pango--paint-echo-area r frame)
      (setf (nth 3 previous) state))))

(defun nelisp-gui-pango--paint-retained-cursor (r handle)
  "Paint cursor damage directly using the last complete window scene."
  (let* ((previous (aref r 9))
         (scene (car previous))
         (old-cursor (nth 1 previous))
         (window (car old-cursor))
         (window-scene (car (car scene)))
         (matrix (nth 3 old-cursor))
         (old (nth 6 previous)))
    (when (and window old (buffer-live-p (aref old 0))
               (eq window (car window-scene)) (null (cdr (car scene)))
               (eq window (emacs-window-selected-window))
               (eq matrix (emacs-redisplay--get-matrix handle window))
               (eq old (emacs-redisplay-glyph-matrix-fingerprint matrix))
               ;; Rows of their own height are placed by their offsets;
               ;; line numbers are not, so those go to the main painter.
               (or (not (emacs-redisplay-glyph-matrix-pixel-row-offsets matrix))
                   (not (aref old 16)))
               (equal (nth 1 window-scene) (emacs-window-window-edges window))
               ;; This path does not repaint the scrollbar.  Let the main
               ;; painter reconcile a range whose slider has moved.
               (nelisp-gui-pango--retained-scrollbar-p
                window (nelisp-gui-pango--current-frame))
               (not (or (bound-and-true-p nelisp-gui-menu--popup)
                        (bound-and-true-p nelisp-gui-menu--dropdowns)
                        (bound-and-true-p nelisp-gui-tooltip--state)
                        (> (or (bound-and-true-p emacs-minibuffer--depth) 0) 0)))
               (nelisp-gui-pango--retained-echo-p previous)
               (not emacs-window--decorations-dirty)
               (= (nth 3 scene) nelisp-gui-pango-left-fringe)
               (= (nth 4 scene) nelisp-gui-pango-right-fringe)
               (= (nth 5 scene) nelisp-gui-pango-margin)
               (or (not (bound-and-true-p nelisp-gui-frontend--paint-needed))
                   ;; The input loop schedules paint even for a motion key.
                   ;; Other commands may change non-window scene contents.
                   (memq last-command '(next-line previous-line forward-char
                                        backward-char left-char right-char
                                        move-beginning-of-line move-end-of-line))))
      (let* ((buffer (aref old 0))
             (mode (aref old 16))
             (emacs-redisplay--xcb-paint-overlay-layer t)
             (emacs-redisplay--xcb-paint-overlay-snapshot :capture)
             (emacs-redisplay--pixel-cell-width nelisp-gui-pango-cell-width)
             (emacs-redisplay--pixel-row-capacity (aref old 28))
             (emacs-redisplay--pixel-truncation-glyph (aref old 29))
             (emacs-redisplay--pixel-truncation-width (aref old 30))
             (emacs-redisplay--pixel-left-fringe-hidden (aref old 31))
             (emacs-redisplay--pixel-right-fringe-hidden (aref old 32))
             (emacs-redisplay--cursor-number-label-only (memq mode '(t relative)))
             (window-id (emacs-window-id window))
             (cache (cdr (assq window-id (aref r 8))))
             (rows (emacs-redisplay-glyph-matrix-rows matrix))
             (inputs (emacs-redisplay-glyph-matrix-line-cache matrix))
             (dirty (emacs-redisplay-glyph-matrix-dirty-set matrix))
             (old-position (nth 2 old-cursor))
             (old-index (car old-position))
             (offsets (emacs-redisplay-glyph-matrix-pixel-row-offsets matrix)))
        (when (and (vectorp cache) (>= (length cache) (length rows))
                   (nelisp-gui-pango--cursor-cell-restorable-p
                    (aref inputs old-index) (aref rows old-index))
                   (emacs-redisplay--try-xcb-cursor-move handle window))
          (let* ((cursor (nelisp-gui-pango--cursor-cell-for-point
                          matrix (point) buffer
                          ;; The move above located this same point.
                          (and (eql (point) (emacs-window-point window))
                               (emacs-redisplay-glyph-matrix-cursor matrix))))
                 (previous-overlays (cdr (assq window (nth 5 previous))))
                 (overlays (unless (eq emacs-redisplay--xcb-paint-overlay-snapshot :capture)
                             emacs-redisplay--xcb-paint-overlay-snapshot))
                 (overlay-rows
                  (nelisp-gui-pango--paint-overlay-rows previous-overlays overlays matrix)))
            (when (and cursor
                       (or (not mode) (null overlay-rows))
                       (nelisp-gui-pango--retained-damage-supported-p
                        rows inputs dirty mode overlay-rows
                        (and (not (aref old 31)) (not (aref old 32)))))
              (let* ((frame (nelisp-gui-pango--current-frame))
                     (edges (nth 1 window-scene))
                     (geometry (nth 2 window-scene))
                     (nelisp-gui-pango--frame-fringes
                      (cons nelisp-gui-pango-left-fringe nelisp-gui-pango-right-fringe))
                     (nelisp-gui-pango-left-fringe (plist-get geometry :left-fringe))
                     (nelisp-gui-pango-right-fringe (plist-get geometry :right-fringe))
                     (row-height (emacs-frame-frame-char-height frame))
                     (nelisp-gui-pango--body-y-offset (emacs-frame-pixels-body-y 0 frame))
                     (body-top (+ nelisp-gui-pango--body-y-offset
                                  (* (nth 1 edges) row-height)))
                     (inset (plist-get geometry :grid-origin))
                     (left (plist-get geometry :text-left))
                     (right (plist-get geometry :text-right))
                     (shape (nelisp-gui-pango--cursor-shape frame buffer))
                     (new-cursor (list window (car cursor) cursor matrix shape))
                     (nelisp-gui-pango--paint-colors (nth 7 previous)))
                (unless (aref dirty old-index)
                  (let ((nelisp-gui-pango--row-input (aref inputs old-index))
                        (nelisp-gui-pango--row-paint-overlays
                         (nelisp-gui-pango--row-paint-spans (aref rows old-index) overlays)))
                    (nelisp-gui-pango--restore-old-cursor-cell
                     r rows (length rows) cursor old-position edges left right body-top
                     row-height offsets inset nil (not (equal shape (nth 4 old-cursor)))
                     (nth 4 old-cursor))))
                (when mode
                  (let ((nelisp-gui-pango--number-label-context
                         (nelisp-gui-pango--cursor-number-label-context
                          r window-id buffer mode
                          (emacs-redisplay-glyph-row-line-number-value (aref rows (car cursor)))
                          t)))
                    (nelisp-gui-pango--paint-cursor-number-only-rows
                     r rows cache dirty (length rows) cursor edges left right body-top
                     row-height nil 0 nil inset old-position nil nil
                     (not (equal shape (nth 4 old-cursor))) (nth 4 old-cursor))
                    (nelisp-gui-pango--clear-cursor-number-damage rows inputs dirty (length rows))))
                (dotimes (index (length dirty))
                  (when (aref dirty index)
                    (let ((row (aref rows index)) (input (aref inputs index)))
                      (if (eq (car-safe input) :mode)
                          (nelisp-gui-pango--paint-retained-mode-line
                           r row edges geometry index (+ body-top (* index row-height)) row-height)
                        (let ((nelisp-gui-pango--row-y-offset
                               (and offsets (aref offsets index))))
                          (nelisp-gui-pango--paint-retained-text-row
                           r row input (nelisp-gui-pango--row-paint-spans row overlays)
                           index edges geometry body-top row-height
                           (and offsets (nelisp-gui-pango--text-bottom
                                         inputs body-top row-height)))))
                      (aset dirty index nil))))
                (nelisp-gui-pango--draw-cursor
                 r new-cursor window-scene frame
                 (+ body-top (* (car cursor) row-height)))
                (nelisp-gui-pango--retained-echo-clear r previous frame)
                (nelisp-gui-pango--finish-paint r)
                (setf (nth 1 previous) new-cursor
                      (nth 5 previous) (and overlays (list (cons window overlays)))
                      (nth 6 previous) (emacs-redisplay-glyph-matrix-fingerprint matrix)
                      (nth 9 previous) (nelisp-gui-pango--edit-snapshot buffer))
                (let* ((saved (nelisp-gui-pango--cached-matrix-fingerprint r window-id))
                       (current (nth 6 previous)))
                  ;; The cursor guard already compared all other inputs.
                  (aset saved 2 (aref current 2))
                  (aset saved 7 (aref current 7))
                  (aset saved 23 (aref current 23)))
                (emacs-redisplay--clear-frame-line-span-cache)
                t))))))))

(defun nelisp-gui-pango-retained-current-p (r handle)
  "Whether R's last complete paint still shows HANDLE's selected window.
The frontend asks after timers ran while no paint was pending.  A paint
would then draw nothing when the selected window is the frame's only
window and its inputs, paint overlays, cursor shape and echo area are
unchanged.  The mode line is not evaluated again: as in GNU Emacs, code
that changes its inputs calls `force-mode-line-update', which drops the
retained matrix."
  (let* ((previous (and (vectorp r) (aref r 9)))
         (scene (car previous))
         (old-cursor (nth 1 previous))
         (window (car old-cursor))
         (window-scene (car (car scene)))
         (matrix (nth 3 old-cursor))
         (old (nth 6 previous))
         (buffer (and (vectorp old) (aref old 0))))
    (and window matrix buffer (not nelisp-gui-pango-force-paint)
         (buffer-live-p buffer)
         (eq buffer (current-buffer))
         (eq window (emacs-window-selected-window))
         (eq buffer (emacs-window-window-buffer window))
         (eq window (car window-scene)) (null (cdr (car scene)))
         (eq matrix (emacs-redisplay--get-matrix handle window))
         (eq old (emacs-redisplay-glyph-matrix-fingerprint matrix))
         (not (emacs-redisplay-glyph-matrix-pixel-row-offsets matrix))
         (not (cl-some #'identity (emacs-redisplay-glyph-matrix-dirty-set matrix)))
         (eql (point) (aref old 2))
         (eql (emacs-window-point window) (aref old 7))
         (eql (emacs-window-start window) (aref old 6))
         (equal (nth 1 window-scene) (emacs-window-window-edges window))
         (equal (nth 3 previous) (nelisp-gui-pango--retained-echo-state))
         (not (or (bound-and-true-p nelisp-gui-menu--popup)
                  (bound-and-true-p nelisp-gui-menu--dropdowns)
                  (bound-and-true-p nelisp-gui-tooltip--state)))
         (not emacs-window--decorations-dirty)
               (= (nth 3 scene) nelisp-gui-pango-left-fringe)
         (= (nth 4 scene) nelisp-gui-pango-right-fringe)
         (= (nth 5 scene) nelisp-gui-pango-margin)
         (nelisp-gui-pango--retained-scrollbar-p
          window (nelisp-gui-pango--current-frame))
         (equal (nelisp-gui-pango--cursor-shape
                 (nelisp-gui-pango--current-frame) buffer)
                (nth 4 old-cursor))
         (let ((inputs (emacs-redisplay--xcb-window-inputs-unchanged-p
                        window old nelisp-gui-pango-cell-width)))
           (and inputs
                (equal (car inputs) (cdr (assq window (nth 5 previous)))))))))

(defvar nelisp-gui-pango--retained-edit-count 0)

(defun nelisp-gui-pango--retained-edit-overlays-moved-p (old new)
  "Whether fingerprints OLD and NEW hold the same layout overlays.
Their bounds may differ only as the one-character edit between OLD's
point and NEW's point moves them, as when typing at a folded heading."
  (let ((before (aref old 49)) (after (aref new 49))
        (from (aref old 2)) (to (aref new 2)))
    (or (equal before after)
        (and (integerp from) (integerp to)
             (cond ((= to (1+ from))
                    (emacs-redisplay--overlay-fingerprint-shifted-p
                     before after from from 1))
                   ((= to (1- from))
                    (emacs-redisplay--overlay-fingerprint-shifted-p
                     before after to from -1)))))))

(defvar nelisp-gui-pango--edit-rebuild nil
  "What a retained edit rebuilt in this paint: matrix, window and inputs, or nil.
`nelisp-gui-pango-paint' binds it.  When the retained edit declines after its
rebuild, the full painter uses that matrix instead of building it again.  The
painter clears it before anything that can run Lisp, so overlays and settings
cannot have changed since the rebuild.")

(defun nelisp-gui-pango--paint-retained-edit (r handle)
  "Paint a single-line printable insertion using the retained row cache.
Fall back when the change affects window layout or any row outside the edit."
  (let* ((previous (aref r 9))
         (scene (car previous))
         (old-cursor (nth 1 previous))
         (window (car old-cursor))
         (window-scene (car (car scene)))
         (matrix (nth 3 old-cursor))
         (old (nth 8 previous))
         (edit-state (nth 9 previous))
         ;; The retained snapshot can outlive its buffer (a prompt buffer
         ;; killed before the next read repaints); fall back to a full paint.
         (buffer (and old (buffer-live-p (aref old 0)) (aref old 0)))
         (edit-char (and buffer (with-current-buffer buffer (char-before (point)))))
         (edit-candidate
          (and buffer (eq (car-safe edit-state) buffer)
               (with-current-buffer buffer
                 (or (and (= (buffer-size) (1+ (nth 1 edit-state)))
                          (= (point) (1+ (nth 2 edit-state))))
                     (and (= (buffer-size) (1- (nth 1 edit-state)))
                          (= (point) (1- (nth 2 edit-state)))))))))
    ;; Only a printable ASCII edit can take this path; test that before the
    ;; fingerprint and window scans so newline edits fall back at once.
    (when (and edit-candidate (integerp edit-char)
               (>= edit-char 32) (<= edit-char 126)
               window old
               (eq window (car window-scene)) (null (cdr (car scene)))
               (eq window (emacs-window-selected-window))
               ;; This path does not repaint the scrollbar, so it must not
               ;; leave a slider that the edit has moved.
               (nelisp-gui-pango--retained-scrollbar-p
                window (nelisp-gui-pango--current-frame))
               (eq matrix (emacs-redisplay--get-matrix handle window))
               (emacs-redisplay--fingerprints-equal-except-indices
                old (nelisp-gui-pango--cached-matrix-fingerprint
                     r (emacs-window-id window)) '(1 2 4 5 7 23 39 51))
               (nelisp-gui-pango--tab-only-row-offsets-p matrix)
               (equal (nth 1 window-scene) (emacs-window-window-edges window))
               ;; Line numbers always decline: do so before the rebuild.
               (not (aref old 16))
               (null (nth 5 previous))
               (not emacs-window--decorations-dirty)
               (= (nth 3 scene) nelisp-gui-pango-left-fringe)
               (= (nth 4 scene) nelisp-gui-pango-right-fringe)
               (= (nth 5 scene) nelisp-gui-pango-margin)
               (not (or (bound-and-true-p nelisp-gui-menu--popup)
                        (bound-and-true-p nelisp-gui-menu--dropdowns)
                        (bound-and-true-p nelisp-gui-tooltip--state)
                        (> (or (bound-and-true-p emacs-minibuffer--depth) 0) 0))))
      (let* ((buffer (aref old 0))
             (mode (aref old 16))
             ;; The command loop paints before any redisplay has rebuilt the
             ;; matrix for this edit.  Rebuild it here with the painter's
             ;; pixel context, as the retained cursor path does; the dirty
             ;; set then names the rows the edit changed.
             (new (let ((current (emacs-redisplay-glyph-matrix-fingerprint
                                  matrix)))
                    (if (and (vectorp current) (> (length current) 2)
                             (eql (aref current 2)
                                  (with-current-buffer buffer (point))))
                        current
                      (let ((emacs-redisplay--xcb-paint-overlay-layer t)
                            (emacs-redisplay--pixel-cell-width
                             nelisp-gui-pango-cell-width)
                            (emacs-redisplay--pixel-row-capacity (aref old 28))
                            (emacs-redisplay--pixel-truncation-glyph (aref old 29))
                            (emacs-redisplay--pixel-truncation-width (aref old 30))
                            (emacs-redisplay--pixel-left-fringe-hidden (aref old 31))
                            (emacs-redisplay--pixel-right-fringe-hidden (aref old 32))
                            (emacs-redisplay--cursor-number-label-only
                             (memq mode '(t relative))))
                        (when (eq matrix (emacs-redisplay-redisplay-window
                                          handle window))
                          (setq nelisp-gui-pango--edit-rebuild
                                (list matrix window
                                      (emacs-redisplay--rebuild-inputs window)))))
                      (emacs-redisplay-glyph-matrix-fingerprint matrix))))
             (rows (emacs-redisplay-glyph-matrix-rows matrix))
             (inputs (emacs-redisplay-glyph-matrix-line-cache matrix))
             (dirty (emacs-redisplay-glyph-matrix-dirty-set matrix))
             (old-spans (and old (aref old 23)))
             (new-spans (and new (aref new 23)))
             (mode-spans-changed
              (not (equal (car-safe old-spans) (car-safe new-spans))))
             (header-spans-changed
              (not (equal (cadr old-spans) (cadr new-spans))))
             (stable-inputs
              (and (emacs-redisplay--fingerprints-equal-except-indices
                    old new '(1 2 4 5 7 23 39 49 51))
                   (nelisp-gui-pango--retained-edit-overlays-moved-p old new)))
             (single-window-p
              (= 1 (cl-count buffer
                             (mapcar #'emacs-window-window-buffer
                                     (emacs-window-window-list)))))
             ;; A layout overlay snapshot holds every overlay in the window,
             ;; all of them rendered into the rebuilt matrix rows, and
             ;; STABLE-INPUTS proves the edit only moved them.  Without one,
             ;; paint-only overlays would be drawn after layout, which this
             ;; path does not do, so the window must have none.  A snapshot
             ;; of only hiding overlays leaves face-only overlays to paint.
             (no-overlay-p
              (or (and (aref old 49) (aref new 49)
                       (or (not (emacs-redisplay--layout-overlays-hide-only-p
                                 (aref new 49)))
                           (null (nelisp-gui-pango--paint-spans
                                  buffer (aref old 6)
                                  (or (emacs-window-window-parameter
                                       window 'emacs-redisplay-window-end)
                                      (aref new 4))))))
                  (and (null (aref old 49)) (null (aref new 49))
                       (null (emacs-redisplay--overlays-in
                              (aref old 6)
                              (or (emacs-window-window-parameter
                                   window 'emacs-redisplay-window-end)
                                  (aref new 4))
                              buffer)))))
             (text-row nil) (dirty-safe t))
        (when (and (emacs-redisplay--standard-buffer-p buffer)
                   ;; Paint only a matrix that was rebuilt at point.
                   (eq matrix (emacs-redisplay--get-matrix handle window))
                   (vectorp new) (> (length new) 2)
                   (eql (aref new 2) (with-current-buffer buffer (point)))
                   (not mode) stable-inputs single-window-p no-overlay-p
                   (= (length rows) (length inputs))
                   (integerp edit-char) (>= edit-char 32) (<= edit-char 126)
                   (nelisp-gui-pango--retained-echo-p previous))
          (dotimes (index (length dirty))
            (when (aref dirty index)
              (let ((input (aref inputs index)))
                (if (or (eq (car-safe input) :source)
                        (and input (not (memq (car-safe input) '(:tab :header :mode)))))
                    (if text-row
                        (setq dirty-safe nil)
                      (setq text-row index))
                  (unless (eq (car-safe input) :mode)
                    (setq dirty-safe nil))))))
          ;; Some EOB reconciliations update the matrix cursor and glyph row
          ;; without leaving that row's damage bit set.  If the edit remains
          ;; on the same cached source row, repaint that row directly.  A row
          ;; wrap or a viewport shift changes the cursor row and stays on the
          ;; full painter path.
          (when (and dirty-safe (null text-row)
                     (emacs-redisplay-glyph-matrix-cursor matrix)
                     (= (car (emacs-redisplay-glyph-matrix-cursor matrix))
                        (cadr old-cursor))
                     (integerp (cadr old-cursor))
                     (< (cadr old-cursor) (length inputs))
                     (let ((kind (car-safe (aref inputs (cadr old-cursor)))))
                       (or (eq kind :source)
                           (and kind (not (memq kind '(:tab :header :mode)))))))
            (setq text-row (cadr old-cursor)))
          (when (and dirty-safe text-row
                     (= text-row (cadr old-cursor))
                     (= (car (emacs-redisplay-glyph-matrix-cursor matrix)) text-row)
                     ;; Under a taller tab line the last text row is clipped
                     ;; by the mode line; leave it to the full painter.
                     (let ((offsets (emacs-redisplay-glyph-matrix-pixel-row-offsets
                                     matrix))
                           (frame (nelisp-gui-pango--current-frame)))
                       (or (null offsets)
                           (let ((row-height (emacs-frame-frame-char-height frame))
                                 (body-top (emacs-frame-pixels-body-y
                                            (nth 1 (nth 1 window-scene)) frame)))
                             (<= (+ body-top (* (1+ text-row) row-height)
                                    (aref offsets text-row))
                                 (nelisp-gui-pango--text-bottom
                                  inputs body-top row-height))))))
            (let* ((frame (nelisp-gui-pango--current-frame))
                   (edges (nth 1 window-scene))
                   (geometry (nth 2 window-scene))
                   (nelisp-gui-pango--frame-fringes
                    (cons nelisp-gui-pango-left-fringe nelisp-gui-pango-right-fringe))
                   (nelisp-gui-pango-left-fringe (plist-get geometry :left-fringe))
                   (nelisp-gui-pango-right-fringe (plist-get geometry :right-fringe))
                   (row-height (emacs-frame-frame-char-height frame))
                   (nelisp-gui-pango--body-y-offset
                    (emacs-frame-pixels-body-y 0 frame))
                   (body-top (+ nelisp-gui-pango--body-y-offset
                                (* (nth 1 edges) row-height)))
                   (offsets (emacs-redisplay-glyph-matrix-pixel-row-offsets matrix))
                   (nelisp-gui-pango--paint-colors (nth 7 previous)))
              (dotimes (index (length dirty))
                (let* ((input (aref inputs index))
                       (kind (car-safe input))
                       (format-row
                        (or (and (eq kind :mode) mode-spans-changed)
                            (and (eq kind :header) header-spans-changed))))
                  (when (or (aref dirty index) format-row
                            (= index text-row))
                    (let ((row (aref rows index))
                          (input (aref inputs index)))
                      (if (eq (car-safe input) :mode)
                          (nelisp-gui-pango--paint-retained-mode-line
                           r row edges geometry index (+ body-top (* index row-height)) row-height)
                        (let ((nelisp-gui-pango--row-y-offset
                               (and offsets (aref offsets index))))
                          (nelisp-gui-pango--paint-retained-text-row
                           r row input nil index edges geometry body-top row-height)))
                      (aset dirty index nil)))))
              (let* ((cursor (emacs-redisplay-glyph-matrix-cursor matrix))
                     (shape (nelisp-gui-pango--cursor-shape frame buffer))
                     (new-cursor (list window (car cursor) cursor matrix shape)))
                (nelisp-gui-pango--draw-cursor
                 r new-cursor window-scene frame
                 (+ body-top (* (car cursor) row-height)))
                (nelisp-gui-pango--retained-echo-clear r previous frame)
                (nelisp-gui-pango--finish-paint r)
                (setf (nth 1 previous) new-cursor
                      (nth 5 previous) nil
                      (nth 6 previous) new
                      (nth 8 previous) (nelisp-gui-pango--fingerprint-snapshot new)
                      (nth 9 previous) (nelisp-gui-pango--edit-snapshot buffer))
                (let ((saved (assq (emacs-window-id window)
                                   (cdr (assq r nelisp-gui-pango--matrix-fingerprints)))))
                  (when saved
                    ;; A cursor move later sets elements of the saved vector;
                    ;; the lists inside are never changed and can be shared.
                    (setcdr saved (copy-sequence (nth 8 previous)))))
                (setq nelisp-gui-pango--retained-edit-count
                      (1+ nelisp-gui-pango--retained-edit-count)
                      nelisp-gui-pango--rows-shifted t)
                (emacs-redisplay--clear-frame-line-span-cache)
                t))))))))

(defun nelisp-gui-pango-paint (r handle)
  "Reconcile the retained Cairo surface with HANDLE."
  ;; Scroll before the fast painters compare the window with its last paint.
  (let* ((nelisp-gui-pango--edit-rebuild nil)
         (window (emacs-window-selected-window))
         (emacs-redisplay--hscroll-pending nil)
         (_ (emacs-redisplay--auto-hscroll window t))
         (emacs-redisplay--hscroll-checked window)
         (surface
          (if (and (not nelisp-gui-pango-force-paint)
                   (not (bound-and-true-p nelisp-gui-frontend--redisplay-trace-enabled))
                   (not (bound-and-true-p nemacs-main--startup-trace-on))
                   (not (bound-and-true-p nelisp-gui-frontend--timing))
                   (or (nelisp-gui-pango--paint-retained-edit r handle)
                       (nelisp-gui-pango--paint-retained-cursor r handle)))
              (aref r 4)
            (nelisp-gui-pango--paint-frame r handle))))
    ;; The scroll is no longer 0 when this paints a second time.
    (if (and emacs-redisplay--hscroll-pending
             (emacs-redisplay--late-hscroll
              handle window emacs-redisplay--hscroll-pending))
        (nelisp-gui-pango-paint r handle)
      (when nelisp-gui-pango--dirty-images
        ;; A popup menu lies over the text: paint all of it in order then.
        (if (bound-and-true-p nelisp-gui-menu--popup)
            (progn (setq nelisp-gui-pango--dirty-images nil)
                   (let ((nelisp-gui-pango-force-paint t))
                     (setq surface (nelisp-gui-pango--paint-frame r handle))))
          (nelisp-gui-pango--repaint-images r handle)))
      surface)))

(defun nelisp-gui-pango--paint-frame (r handle)
  "Paint only damaged matrix rows, restoring old and new cursor rows.
The per-row cell maps survive unchanged paints and their positions shift
lazily with shared glyph rows.  Expose/resize and menu changes force repaint."
  (nelisp-gui-xcb-check (aref r 7))
  (setq nelisp-gui-pango--trace-fields
        (and (or (getenv-internal "NELISP_REDISPLAY_TRACE")
                 (bound-and-true-p nemacs-main--startup-trace-on))
             (let ((frame (nelisp-gui-pango--current-frame)))
               (vector 0.0 0.0 0.0 0.0 0.0 0.0 0.0 0.0 0.0 0.0 0.0
                       0 0 (emacs-frame-frame-pixel-width frame)
                       (emacs-frame-frame-pixel-height frame)
                       0.0 0.0 0.0 0.0 0.0 0.0 0.0 0.0 0.0 0.0 0.0
                       0 nil 0 0 0 0.0 0.0)))
        nelisp-gui-pango--trace-paint-start
        (and (or (getenv-internal "NELISP_REDISPLAY_TRACE")
                 (bound-and-true-p nemacs-main--startup-trace-on))
             (float-time))
        nelisp-gui-pango--trace-preflight-start
        (and nelisp-gui-pango--trace-fields (float-time))
        nelisp-gui-pango--trace-runs-shaped 0)
  (when (bound-and-true-p nemacs-main--startup-trace-on)
    (setq nelisp-gui-pango--startup-font-realizations 0
          nelisp-gui-pango--startup-fontset-rules nil
          nelisp-gui-pango--startup-window-setup-start nil
          nelisp-gui-pango--startup-matrix-start nil))
  (let* ((emacs-redisplay--pixel-cell-width nelisp-gui-pango-cell-width)
         (emacs-redisplay--face-resolution-key
          (or emacs-redisplay--face-resolution-key
              (emacs-redisplay--face-resolution-context-key)))
         (mini-preflight-key nil))
   (let* ((mini (and (boundp 'emacs-minibuffer--window)
                     emacs-minibuffer--window))
          (active (and (boundp 'emacs-minibuffer--depth)
                       (> emacs-minibuffer--depth 0)))
          (buffer (and mini (emacs-window-window-buffer mini)))
          (text (cond (active (emacs-redisplay--buffer-string buffer))
                      ((and (boundp 'emacs-special-buffers-echo-message)
                            (stringp emacs-special-buffers-echo-message))
                       emacs-special-buffers-echo-message)
                      (t "")))
          (mini-height (and mini (emacs-window-window-height mini)))
          (idle-key (and mini (not active)
                         (list mini (emacs-window-window-width mini) mini-height
                               (and (boundp 'emacs-special-buffers-echo-message)
                                    emacs-special-buffers-echo-message)
                               (and (boundp 'resize-mini-windows) resize-mini-windows)
                               (and (boundp 'max-mini-window-height) max-mini-window-height)))))
     ;; A persistent echo message can keep the mini-window expanded. Its
     ;; unchanged layout does not need geometry and font queries on each key.
     (unless (and idle-key (not nelisp-gui-pango-force-paint)
                  (equal idle-key (nth 4 (aref r 9))))
       ;; Resizing the mini window can run Lisp.
       (when mini (setq nelisp-gui-pango--edit-rebuild nil))
       (emacs-window-builtins--preflight-mini-window mini active text mini-height))
     (setq mini-preflight-key idle-key))
  (nelisp-gui-pango--trace-add-ms 31 nelisp-gui-pango--trace-preflight-start)
  (setq nelisp-gui-pango--trace-preflight-start nil)
  (let* ((scene-start (and nelisp-gui-pango--trace-fields (float-time)))
         (frame (nelisp-gui-pango--current-frame))
         (nelisp-gui-pango--paint-colors
          (cons (nelisp-gui-pango--configured-color
                 'foreground-color nelisp-gui-pango-foreground
                 nelisp-gui-pango--default-foreground)
                (nelisp-gui-pango--configured-color
                 'background-color nelisp-gui-pango-background
                 nelisp-gui-pango--default-background)))
         (nelisp-gui-pango--body-y-offset
          (emacs-frame-pixels-body-y 0 frame))
         (windows (emacs-window-window-list))
         (previous (aref r 9))
         (reuse-scene
          (nelisp-gui-pango--reuse-scene-p
           previous windows
           (or nelisp-gui-pango-force-paint emacs-window--decorations-dirty)
           (and (boundp 'nelisp-gui-frontend--paint-needed)
                nelisp-gui-frontend--paint-needed)))
         (window-scenes
          (if reuse-scene
              (car (car previous))
            (mapcar (lambda (w)
                      (list w (emacs-window-window-edges w)
                            (nelisp-gui-pango--window-geometry w frame)))
                    windows)))
         (fringe-background
          (if reuse-scene (nth 1 (car previous))
            (nelisp-gui-pango--fringe-background frame)))
         (scene
          (if reuse-scene
              (car previous)
            (list window-scenes
                  fringe-background
                  (and (boundp 'nelisp-gui-menu--popup) nelisp-gui-menu--popup)
                  nelisp-gui-pango-left-fringe nelisp-gui-pango-right-fringe
                  nelisp-gui-pango-margin
                  (when (> (emacs-frame-menu-bar-lines frame) 0)
                    (and (fboundp 'nelisp-gui-menu--top-level-items)
                         (mapcar (lambda (item) (copy-sequence (car item)))
                                 (nelisp-gui-menu--top-level-items))))
                  (when (> (emacs-frame-tool-bar-lines frame) 0)
                    (and (fboundp 'nelisp-gui-toolbar--signature)
                         (nelisp-gui-toolbar--signature
                          (nelisp-gui-toolbar--items))))
                  (when (fboundp 'nelisp-gui-scrollbar-width)
                    (list (emacs-frame-frame-parameter frame 'vertical-scroll-bars)
                          (nelisp-gui-scrollbar-width)))
                  (and (boundp 'emacs-minibuffer--depth)
                       emacs-minibuffer--depth)
                  (and (boundp 'nelisp-gui-menu--popup)
                       (copy-tree nelisp-gui-menu--popup))
                  (and (boundp 'nelisp-gui-menu--dropdowns)
                       (mapcar (lambda (dropdown)
                                 (list (copy-tree (aref dropdown 2))
                                       (copy-tree (aref dropdown 3))
                                       (aref dropdown 4) (aref dropdown 5)
                                       (aref dropdown 6) (aref dropdown 7)
                                       (aref dropdown 8) (aref dropdown 9)))
                               nelisp-gui-menu--dropdowns))
                  (and (boundp 'nelisp-gui-tooltip--state)
                       nelisp-gui-tooltip--state
                       (append nelisp-gui-tooltip--state nil)))))
         ;; Read after the window loop, once redisplay has set each window's
         ;; start and end; a range read here lags one paint behind.
         (scrollbar-state nil)
         (echo-state (list (and (boundp 'emacs-special-buffers-echo-message)
                                emacs-special-buffers-echo-message)
                           (and (boundp 'emacs-minibuffer--depth)
                                emacs-minibuffer--depth)))
         (full (or nelisp-gui-pango-force-paint
                   (prog1 emacs-window--decorations-dirty
                     (setq emacs-window--decorations-dirty nil))
                   (not (equal scene (car previous)))))
         ;; A new scene evaluates the items of a displayed menu or tool bar,
         ;; which can run Lisp.  Every key of the command loop builds one.
         (_ (unless (or reuse-scene
                        (and (= (emacs-frame-menu-bar-lines frame) 0)
                             (= (emacs-frame-tool-bar-lines frame) 0)))
              (setq nelisp-gui-pango--edit-rebuild nil)))
         (_trace-scene-time (nelisp-gui-pango--trace-add-ms 0 scene-start))
         (echo-dirty (or full (not (equal echo-state (nth 3 previous)))))
         (old-cursor (cadr previous))
         (selected (emacs-window-selected-window))
         (painted 0) (total 0) (new-cursor nil)
         (cursor-redraw nil) (paint-fingerprints nil) (paint-overlays nil)
         (ghost-cursors nil))
    (let ((clear-start (and nelisp-gui-pango--trace-fields (float-time))))
      (when full
        (setq nelisp-gui-pango--cells-dirty t)
        (aset r 8 nil)
        (nelisp-gui-pango--clear-layouts r)
        (nelisp-gui-pango--source r nelisp-gui-pango-background)
        (nelisp-gui-xcb-fast-call "cairo_paint" [:void :pointer] (aref r 1))
        (nelisp-gui-pango--paint-child-frame-border r frame))
      (nelisp-gui-pango--trace-add-ms 15 clear-start))
    (let ((window-loop-start
           (and nelisp-gui-pango--trace-fields (float-time))))
    (dolist (w windows)
      (when (emacs-window-leaf-p w)
        (let* ((window-setup-start
                (and nelisp-gui-pango--trace-fields
                     (let ((started (float-time)))
                       (when (bound-and-true-p nemacs-main--startup-trace-on)
                         (setq nelisp-gui-pango--startup-window-setup-start started))
                       started)))
               (window-scene (assq w window-scenes))
               (geometry (nth 2 window-scene))
               (buffer (emacs-window-window-buffer w))
               (nelisp-gui-pango--frame-fringes
                (or nelisp-gui-pango--frame-fringes
                (cons nelisp-gui-pango-left-fringe
                nelisp-gui-pango-right-fringe)))
               (nelisp-gui-pango-left-fringe
                (plist-get geometry :left-fringe))
               (nelisp-gui-pango-right-fringe
                (plist-get geometry :right-fringe))
               (number-mode
                (emacs-redisplay--ml-local 'display-line-numbers buffer nil))
               (truncate-p
                (nelisp-gui-pango--window-truncate-lines-p w buffer))
               (no-special-glyphs (and (fboundp 'emacs-frame-frame-parameter)
                                       (emacs-frame-frame-parameter frame 'no-special-glyphs)))
               (truncation-width
                (and (or (= nelisp-gui-pango-left-fringe 0)
                         (= nelisp-gui-pango-right-fringe 0))
                     truncate-p (not no-special-glyphs)
                     (nelisp-gui-pango--special-glyph-pixel-width ?$)))
               (continuation-width
                (nelisp-gui-pango--continuation-width
                 truncate-p no-special-glyphs))
               (pixel-row-capacity
                (nelisp-gui-pango--pixel-row-capacity
                 (- (plist-get geometry :text-right)
                    (plist-get geometry :text-left))
                 truncate-p no-special-glyphs
                 (emacs-window-window-buffer w)))
               (m (let ((emacs-redisplay--pixel-cell-width nelisp-gui-pango-cell-width)
                        (emacs-redisplay--pixel-row-capacity pixel-row-capacity)
                        (emacs-redisplay--pixel-truncation-width truncation-width)
                        (emacs-redisplay--pixel-left-fringe-hidden
                         (= nelisp-gui-pango-left-fringe 0))
                        (emacs-redisplay--pixel-right-fringe-hidden
                         (= nelisp-gui-pango-right-fringe 0))
                        (emacs-redisplay--pixel-truncation-glyph
                         (and truncate-p t)))
                    ;; The matrix call includes core redisplay work such as
                    ;; mode-line evaluation and row building. Keep it separate
                    ;; from Pango's surrounding window-setup time.
                    (nelisp-gui-pango--trace-add-ms 16 window-setup-start)
                    (when nelisp-gui-pango--startup-window-setup-start
                      (setq nelisp-gui-pango--startup-window-setup-start nil))
                    (let ((matrix-start
                           (and nelisp-gui-pango--trace-fields
                                (let ((started (float-time)))
                                  (when (bound-and-true-p nemacs-main--startup-trace-on)
                                    (setq nelisp-gui-pango--startup-matrix-start started))
                                  started)))
                          (start (and (boundp 'nelisp-gui-frontend--timing)
                                      nelisp-gui-frontend--timing (float-time))))
                    (let ((emacs-redisplay--cursor-number-label-only
                           (memq number-mode '(t relative)))
                          (emacs-redisplay--xcb-paint-overlay-layer t))
                      (prog1 (or (and (not number-mode)
                                      (emacs-redisplay--rebuilt-matrix
                                       nelisp-gui-pango--edit-rebuild w
                                       pixel-row-capacity truncate-p
                                       truncation-width
                                       nelisp-gui-pango-left-fringe
                                       nelisp-gui-pango-right-fringe))
                                 (nelisp-gui-pango--redisplay-window-matrix
                                  handle w))
                        ;; Another window's redisplay can run Lisp.
                        (setq nelisp-gui-pango--edit-rebuild nil)
                        (nelisp-gui-pango--trace-add-ms 22 matrix-start)
                        (when nelisp-gui-pango--startup-matrix-start
                          (setq nelisp-gui-pango--startup-matrix-start nil))
                        (setq window-setup-start
                              (and nelisp-gui-pango--trace-fields (float-time)))
                        (when matrix-start
                          (when (bound-and-true-p nemacs-main--startup-trace-on)
                            (setq nelisp-gui-pango--startup-window-setup-start
                                  window-setup-start)))
                        (when start
                          (setq nelisp-gui-frontend--timing-redisplay
                                (+ nelisp-gui-frontend--timing-redisplay
                                   (- (float-time) start)))))))))
               (edges (nth 1 window-scene))
               (body-top (emacs-frame-pixels-body-y (nth 1 edges) frame))
               (row-pixel-height (emacs-frame-frame-char-height frame))
               (pixel-left (plist-get geometry :left))
               (pixel-right (plist-get geometry :right))
               (rows (emacs-redisplay-glyph-matrix-rows m))
               (row-offsets (emacs-redisplay-glyph-matrix-pixel-row-offsets m))
               (height (emacs-redisplay-glyph-matrix-height m))
               (inputs (emacs-redisplay-glyph-matrix-line-cache m))
               (header-height (if (and inputs (eq (car-safe (aref inputs 0)) :header))
                                  row-pixel-height 0))
               (dirty (emacs-redisplay-glyph-matrix-dirty-set m))
               (cursor (and (eq w selected)
                            (let ((point (if (eq (current-buffer)
                                                (emacs-window-window-buffer w))
                                             (point)
                                           (emacs-window-window-point w))))
                              (if point
                                  (nelisp-gui-pango--cursor-cell-for-point m point buffer)
                                (emacs-redisplay-glyph-matrix-cursor m)))))
               (cursor-shape
                (and cursor (nelisp-gui-pango--cursor-shape frame buffer)))
               (cursor-point-line
                (and cursor (< (car cursor) height)
                     (emacs-redisplay-glyph-row-line-number-value
                      (aref rows (car cursor)))))
               (cache-state
                (nelisp-gui-pango--window-row-cache r (emacs-window-id w) height))
               (cache (aref cache-state 0))
               (cache-rebuilt (aref cache-state 1))
               (cached-window (assq (emacs-window-id w) (aref r 8)))
               (ghost-cursor
                (nelisp-gui-pango--ghost-cursor
                 w selected m frame buffer cache dirty))
               (matrix-fingerprint (emacs-redisplay-glyph-matrix-fingerprint m))
               (saved-fingerprint
                (nelisp-gui-pango--cached-matrix-fingerprint
                 r (emacs-window-id w)))
               (window-overlays
                (and matrix-fingerprint
                     (emacs-redisplay--layout-overlays-hide-only-p
                      (aref matrix-fingerprint 49))
                     (nelisp-gui-pango--paint-spans
                      buffer (aref matrix-fingerprint 6)
                      (emacs-window-window-parameter w 'emacs-redisplay-window-end))))
               (paint-overlay-damage
                (nelisp-gui-pango--paint-overlay-rows
                 (cdr (assq w (nth 5 previous))) window-overlays m))
               (next-cursor
                (and cursor (list w (car cursor) cursor m cursor-shape)))
               (cursor-changed
                (and (or (eq w selected) (and old-cursor (eq w (car old-cursor))))
                     (not (nelisp-gui-pango--cursor-state-equal-p
                           old-cursor next-cursor))))
               (skip-row-loop
                (nelisp-gui-pango--skip-unchanged-rows-p
                 full cache-rebuilt cached-window saved-fingerprint
                 matrix-fingerprint dirty cursor-changed (length cache) height))
               (cursor-only-row-scan
                (nelisp-gui-pango--cursor-only-row-scan-p
                 full saved-fingerprint matrix-fingerprint dirty cursor-changed
                 cache height))
               (text-bottom (and (not skip-row-loop) row-offsets
                                 (nelisp-gui-pango--text-bottom
                                  inputs body-top row-pixel-height)))
               (text-left (plist-get geometry :text-left))
               (text-right (plist-get geometry :text-right))
               (inset (- text-left pixel-left))
               (right-inset (- pixel-right text-right))
               (text-inset (plist-get geometry :grid-origin))
               (indicator-map
                (and (boundp 'fringe-indicator-alist)
                     (if (emacs-redisplay--standard-buffer-p buffer)
                         (buffer-local-value 'fringe-indicator-alist buffer)
                       (default-value 'fringe-indicator-alist))))
               (region (when (and (eq w selected) (boundp 'mark-active) mark-active)
                         (let ((mark (emacs-mouse-mark)) (point (nelisp-gui-frontend--point)))
                           (and mark (cons (min point mark) (max point mark))))))
               (restore-cursor-cell
                (and cursor-only-row-scan (not number-mode) (not region)
                     (not row-offsets) old-cursor (eq w (car old-cursor))
                     (let ((index (cadr old-cursor)))
                       (and (or (null dirty) (not (aref dirty index)))
                            (nelisp-gui-pango--cursor-cell-restorable-p
                             (aref inputs index) (aref rows index))))))
               (cursor-number-only-fast-path
                (and number-mode
                     (nelisp-gui-pango--cursor-number-only-fast-path-p
                 full saved-fingerprint matrix-fingerprint dirty height
                 cursor-changed number-mode cursor rows cache
                 (and (boundp 'nelisp-gui-menu--popup)
                      nelisp-gui-menu--popup)
                 (and (boundp 'nelisp-gui-menu--dropdowns)
                      nelisp-gui-menu--dropdowns)
                 (and (boundp 'nelisp-gui-tooltip--state)
                      nelisp-gui-tooltip--state)
                 inputs)))
               (nelisp-gui-pango--number-label-context
                (and (memq number-mode '(t relative))
                     (integerp cursor-point-line)
                     (nelisp-gui-pango--cursor-number-label-context
                      r (emacs-window-id w) buffer number-mode cursor-point-line
                      cursor-number-only-fast-path))))
          ;; Measure window and matrix setup once, after the bindings above
          ;; have built the matrix state.  This must not live inside the row
          ;; loop: the window start time would otherwise be counted once per
          ;; row and inflate the stage by roughly the matrix height.
          (nelisp-gui-pango--trace-add-ms 16 window-setup-start)
          (when nelisp-gui-pango--startup-window-setup-start
            (setq nelisp-gui-pango--startup-window-setup-start nil))
          (when next-cursor (setq new-cursor next-cursor))
          (when ghost-cursor (push ghost-cursor ghost-cursors))
          (when window-overlays (push (cons w window-overlays) paint-overlays))
          (when cursor-changed (setq cursor-redraw t))
          (push (cons (emacs-window-id w)
                      (if skip-row-loop saved-fingerprint matrix-fingerprint))
                paint-fingerprints)
          (nelisp-gui-pango--set-window-text-pixel-inset w text-inset)
          (setq total (+ total height))
          (when cursor-number-only-fast-path
            (let ((fast-start
                   (and nelisp-gui-pango--trace-fields (float-time)))
                  (number-paint-before
                   (and nelisp-gui-pango--trace-fields
                        (aref nelisp-gui-pango--trace-fields 25)))
                  (result nil))
              (setq result
                    (nelisp-gui-pango--paint-cursor-number-only-rows
                     r rows cache dirty height cursor edges text-left text-right
                     body-top row-pixel-height row-offsets header-height text-bottom
                     text-inset
                     (and old-cursor (eq w (car old-cursor))
                          (nth 2 old-cursor))
                     region nil
                     (and cursor-changed old-cursor cursor
                          (= (car cursor) (cadr old-cursor))
                          (= (cdr cursor) (cdr (nth 2 old-cursor)))
                          (not (equal cursor-shape (nth 4 old-cursor))))
                     (and old-cursor (eq w (car old-cursor))
                          (nth 4 old-cursor))))
              (nelisp-gui-pango--clear-cursor-number-damage
               rows inputs dirty height)
              (nelisp-gui-pango--trace-add-count 29 (car result))
              (setq painted (+ painted (car result))
                    cursor-redraw (or cursor-redraw (cdr result))
                    ;; Keep the row loop only when a dirty status row also
                    ;; needs the normal painter.  Numbered rows are handled
                    ;; above and skipped individually in that case.
                    skip-row-loop
                    (nelisp-gui-pango--numbered-damage-only-p rows dirty height))
              ;; This path paints only number cells.  Record its inclusive
              ;; duration in number_paint_ms, replacing nested slot-25 timing
              ;; so it is not double-counted, and leave text_rows_ms at zero.
              (nelisp-gui-pango--trace-cursor-number-ms
               fast-start number-paint-before)))
          (when restore-cursor-cell
            (let ((started (and nelisp-gui-pango--trace-fields (float-time)))
                  (nelisp-gui-pango--row-input (aref inputs (cadr old-cursor)))
                  (nelisp-gui-pango--row-paint-overlays
                   (nelisp-gui-pango--row-paint-spans (aref rows (cadr old-cursor))
                                                      window-overlays)))
              (nelisp-gui-pango--restore-old-cursor-cell
               r rows height cursor (nth 2 old-cursor) edges text-left text-right
               body-top row-pixel-height row-offsets text-inset nil
               (not (equal cursor-shape (nth 4 old-cursor))) (nth 4 old-cursor))
              (nelisp-gui-pango--trace-add-ms 9 started)))
          ;; An unchanged cursor remains on the retained Cairo surface. Repaint
          ;; its row only when the cursor moves or the row itself changes.
          (unless skip-row-loop
           (dotimes (i height)
            (unless (or (and cursor-number-only-fast-path
                             (> (or (emacs-redisplay-glyph-row-number-columns
                                     (aref rows i)) 0)
                                0))
                        (and cursor-only-row-scan
                             (not (and (or (vectorp dirty) (bool-vector-p dirty))
                                       (aref dirty i)))
                             (or restore-cursor-cell
                                 (and (not (and old-cursor (eq w (car old-cursor))
                                                (= i (cadr old-cursor))))
                                      (not (and cursor (= i (car cursor))))))))
            (catch 'r53-number-only-row
             (let* (
                   (row (aref rows i)) (old (aref cache i))
                   (number-columns
                    (if number-mode
                        (emacs-redisplay-glyph-row-number-columns row) 0))
                   (number-field
                    (and (> number-columns 0)
                         (nelisp-gui-pango--number-prefix-field row)))
                   (_sync-cursor-number-glyphs
                    (and number-field
                         (fboundp 'emacs-redisplay--sync-cursor-number-row-glyphs)
                         (emacs-redisplay--sync-cursor-number-row-glyphs row)))
                   (row-input (aref inputs i))
                   (mode-or-header-row (memq (car-safe row-input) '(:mode :tab :header)))
                   (partial-mode-line-damage
                    (and (not full) (eq (car-safe row-input) :mode)
                         (emacs-redisplay-glyph-row-mode-line-damage row)))
                   (old-key (and number-mode old (aref old 0)))
                   (number-only-damage
                    (and number-mode
                         (nelisp-gui-pango--number-only-damage-p
                          row old full mode-or-header-row)))
                   (next-row (and (< i (1- height)) (aref rows (1+ i))))
                   (fringe-truncation
                    (if number-only-damage
                        (nth 4 old-key)
                      (and truncate-p (not no-special-glyphs)
                           (nelisp-gui-pango--truncation-indicator-side
                            row indicator-map nelisp-gui-pango-left-fringe
                            nelisp-gui-pango-right-fringe))))
                   ;; GNU marks both ends of a continued line: the row
                   ;; that continues gets the arrow at its end side, the
                   ;; row that continues it the arrow at its start side
                   ;; (left/right swap for right-to-left rows).  A gutter-only
                   ;; update retains the proven unchanged fringe state above.
                   (fringe-continuation
                    (if number-only-damage
                        (nth 3 old-key)
                      (and (not truncate-p) (not no-special-glyphs)
                           (let* ((mapping (assq 'continuation indicator-map))
                                  (ltr (eq (emacs-redisplay-glyph-row-direction row)
                                           'left-to-right))
                                  (prev-row (and (> i 0) (aref rows (1- i))))
                                  (sides nil))
                             (dolist (side
                                      (list
                                       (and (nelisp-gui-pango--continuation-row-p
                                             buffer row next-row)
                                            (if ltr 'right 'left))
                                       (and prev-row
                                            (nelisp-gui-pango--continuation-row-p
                                             buffer prev-row row)
                                            (if ltr 'left 'right))))
                               (when (and side mapping
                                          (if (eq side 'right)
                                              (and (> nelisp-gui-pango-right-fringe 0)
                                                   (eq (nth 2 mapping) 'right-curly-arrow))
                                            (and (> nelisp-gui-pango-left-fringe 0)
                                                 (eq (nth 1 mapping) 'left-curly-arrow))))
                                 (push side sides)))
                             sides))))
                   (row-y-offset (and row-offsets (aref row-offsets i)))
                   (row-height (or (emacs-redisplay-glyph-row-pixel-height row)
                                   row-pixel-height))
                   (y (+ body-top (* i row-pixel-height) (or row-y-offset 0)))
                   (display-height (if (or mode-or-header-row (not row-offsets))
                                       row-height
                                     (max 0 (min row-height (- text-bottom y)))))
                   (old-key (and old (aref old 0)))
                   (fringe-before
                    (and nelisp-gui-pango--trace-fields
                         (aref nelisp-gui-pango--trace-fields 5)))
                   (row-stage-start
                    (and nelisp-gui-pango--trace-fields (float-time))))
              (when (and cursor-only-row-scan number-only-damage)
                (setq painted (1+ painted))
                (nelisp-gui-pango--trace-add-count 28)
                (nelisp-gui-pango--trace-add-count 29)
                (when (and cursor (= i (car cursor)))
                  (setq cursor-redraw t))
                (nelisp-gui-pango--paint-cursor-only-row-number-damage
                 r row old number-field number-columns text-left text-right edges i
                 y display-height row-y-offset text-inset rows height cursor
                 (and cursor-changed old-cursor (eq w (car old-cursor))
                      (nth 2 old-cursor))
                 body-top row-pixel-height row-offsets region
                 (and cursor-changed old-cursor cursor
                      (= i (cadr old-cursor))
                      (= (cdr cursor) (cdr (nth 2 old-cursor)))
                      (not (equal cursor-shape (nth 4 old-cursor))))
                 (and old-cursor (eq w (car old-cursor))
                      (nth 4 old-cursor)))
                (nelisp-gui-pango--trace-add-ms 8 row-stage-start)
                (throw 'r53-number-only-row nil))
              ;; A matrix damage bit plus the semantic input/region/position
              ;; proves that neither pixels nor the hit map changed. Avoid
              ;; reconstructing run keys and cell maps for every unchanged row.
              (if (and (not full) old (not (aref dirty i))
                       (equal (aref inputs i) (car (aref old 0)))
                       (or (null (aref inputs i))
                           (and (equal region (nth 2 (aref old 0)))
                                (= (emacs-redisplay-glyph-row-pos-delta row) (aref old 2))))
                       (equal (emacs-redisplay-glyph-row-start-pos row)
                              (and (> (length old) 4) (aref old 4)))
                       (equal fringe-continuation (nth 3 old-key))
                       (equal fringe-truncation (nth 4 old-key))
                       (or (not row-offsets)
                           (and (equal row-height (nth 5 old-key))
                                (equal row-y-offset (nth 6 old-key))))
                       (not (and cursor-changed old-cursor
                                 (eq w (car old-cursor)) (= i (cadr old-cursor))))
                       (not (and cursor-changed cursor (= i (car cursor)))))
                  nil
		(let* ((row (aref rows i)) (_glyphs (emacs-redisplay-glyph-row-glyphs row))
                       (number-columns
                        (if number-mode
                            (emacs-redisplay-glyph-row-number-columns row) 0))
                       (number-field
                        (and (> number-columns 0)
                             (nelisp-gui-pango--number-prefix-field row)))
                       (_sync-cursor-number-glyphs
                        (and number-field
                             (fboundp 'emacs-redisplay--sync-cursor-number-row-glyphs)
                             (emacs-redisplay--sync-cursor-number-row-glyphs row)))
                       (text-row (or (emacs-redisplay-glyph-row-start-pos row)
                                     (= (emacs-redisplay-glyph-row-used row) 0)
                                     mode-or-header-row))
                       ;; GNU draws mode and header lines across the whole
                       ;; window, fringes and scroll bar included.
                       (nelisp-gui-pango--row-inset
                        ;; Row painting adds the window's first column, so
                        ;; subtract it as the text grid origin does.
                        (cond (mode-or-header-row
                               (- (car (nelisp-gui-pango--window-band geometry))
                                  (* (nth 0 edges) nelisp-gui-pango-cell-width)))
                              (text-row text-inset)
                              (t 0)))
                       (nelisp-gui-pango--row-pos-delta (emacs-redisplay-glyph-row-pos-delta row))
                       (nelisp-gui-pango--region region)
                       (nelisp-gui-pango--row-input (aref inputs i))
                       (nelisp-gui-pango--row-paint-overlays
                        (nelisp-gui-pango--row-paint-spans row window-overlays))
                       ;; Runs in a row cut off at the text bottom clip themselves.
                       (nelisp-gui-pango--row-cleared (>= display-height row-height))
                       ;; Clear on the same shifted baseline used by the row
                       ;; glyphs; a fixed grid Y erases the previous tall row.
                       (y (+ body-top (* i row-pixel-height)
                             (or row-y-offset 0)))
                       (key (list (aref (emacs-redisplay-glyph-matrix-line-cache m) i)
			  (emacs-redisplay-glyph-row-hash row) region fringe-continuation
                          fringe-truncation))
                       ;; With variable row heights a row that only moved
                       ;; or changed height must count as changed too.
                       (_geometry-key
                        (when row-offsets
                          (setq key (nconc key (list row-height row-y-offset)))))
                       (old (aref cache i))
                       ;; The text can scroll without changing the fringe
                       ;; band at this screen row. Preserve its pixels when
                       ;; neither paint includes a marker or a cursor there.
                       (retain-fringe
                        (and (not full) old (not mode-or-header-row)
                             (integerp (emacs-redisplay-glyph-row-start-pos row))
                             (> (length old) 4) (integerp (aref old 4))
                             (eql y (nth 3 (aref old 3)))
                             (eql display-height (nth 4 (aref old 3)))
                             (not row-offsets)
                             (eq (emacs-redisplay-glyph-row-direction row) 'left-to-right)
                             (not (or (emacs-redisplay-glyph-row-left-truncated-p row)
                                      (emacs-redisplay-glyph-row-right-truncated-p row)
                                      fringe-continuation fringe-truncation
                                      (nth 3 old-key) (nth 4 old-key)))
                             (not (and old-cursor (eq w (car old-cursor)) (= i (cadr old-cursor))))
                             (not (and cursor (= i (car cursor))))))
                       (changed (not (and old (equal key (aref old 0)))))
                       (row-start (emacs-redisplay-glyph-row-start-pos row))
                       (old-row-start (and old (> (length old) 4) (aref old 4)))
                       (old-source-offset (and old (> (length old) 5) (aref old 5)))
                       (source-offset
                        (cond
                         ((or changed (not old)) nelisp-gui-pango--row-pos-delta)
                         ((/= (aref old 2) nelisp-gui-pango--row-pos-delta)
                          nelisp-gui-pango--row-pos-delta)
                         ((and (integerp old-row-start) (integerp row-start))
                          (+ (or old-source-offset nelisp-gui-pango--row-pos-delta)
                             (- row-start old-row-start)))
                         (t nelisp-gui-pango--row-pos-delta)))
               (damage (or full changed (memq i paint-overlay-damage)
                   (and cursor-changed old-cursor
                        (eq w (car old-cursor)) (= i (cadr old-cursor)))
                   (and cursor-changed cursor (= i (car cursor)))))
                       )
                  ;; Position-only shifts still change the source positions
                  ;; in the lazy hit map, even when the painted pixels are clean.
                  (when (and (not damage) old
                             (not (equal old-row-start row-start)))
                    (aset cache i
                          (if number-mode
                              (nelisp-gui-pango--row-cache-entry
                               key nelisp-gui-pango--row-pos-delta
                               (and text-row (> display-height 0)
                                    (list row edges text-inset y display-height
                                          source-offset))
                               row-start source-offset row number-field t)
                            (vector key nil nelisp-gui-pango--row-pos-delta
                                    (and text-row (> display-height 0)
                                         (list row edges text-inset y display-height
                                               source-offset))
                                    row-start source-offset)))
                    (setq nelisp-gui-pango--cells-dirty t))
		  (when damage
                    (setq painted (1+ painted))
                    (unless mode-or-header-row
                      (nelisp-gui-pango--trace-add-count 28))
                    (when number-only-damage
                      (nelisp-gui-pango--trace-add-count 29))
                    (when (and cursor (= i (car cursor)))
                      (setq cursor-redraw t))
                    (if (or number-only-damage partial-mode-line-damage)
                        (if number-only-damage
                            (nelisp-gui-pango--paint-number-only-damage
                             r row old number-field number-columns text-left text-right edges i
                             y display-height row-y-offset text-inset)
                          (progn
                            (let ((nelisp-gui-pango--box-span
                                   (nelisp-gui-pango--window-band geometry)))
                              (nelisp-gui-pango--paint-mode-line-cells
                               r row partial-mode-line-damage (nth 0 edges)
                               (+ (nth 1 edges) i) display-height row-y-offset))
                            (nelisp-gui-pango--mode-line-hover
                             r row (car (nelisp-gui-pango--window-band geometry)) y)
                            (emacs-redisplay--set-mode-line-row-damage row nil)))
                      (progn
                    ;; Clear the complete row to erase removed text and cursor.
                    (nelisp-gui-pango--source
                     r (cdr nelisp-gui-pango--paint-colors))
                    (nelisp-gui-pango--rect r (if retain-fringe text-left pixel-left) y
                                            (if retain-fringe (- text-right text-left)
                                              (- pixel-right pixel-left))
                                            display-height)
                    (nelisp-gui-xcb-fast-call "cairo_fill" [:void :pointer] (aref r 1))
                    (when mode-or-header-row
                      ;; Use the realized face the row's glyphs are drawn
                      ;; with, so the band and the text share one colour.
                      (let ((band (nelisp-gui-pango--color
                                   (cdr (assq :background
                                              (emacs-redisplay-realize-face
                                               (cond ((eq (car-safe row-input) :tab)
                                                      'tab-line)
                                                     ((eq (car-safe row-input) :header)
                                                      'header-line)
                                                     ((eq w selected) 'mode-line)
                                                     (t 'mode-line-inactive)))))
                                   nil)))
                        (when band
                          (nelisp-gui-pango--source r band)
                          (let ((span (nelisp-gui-pango--window-band geometry)))
                            (nelisp-gui-pango--rect
                             r (car span) y (- (cdr span) (car span))
                             display-height))
                          (nelisp-gui-xcb-fast-call "cairo_fill" [:void :pointer]
                                               (aref r 1)))))
                    (let ((nelisp-gui-pango--row-number-field number-field)
                          (nelisp-gui-pango--row-y-offset row-y-offset)
                          (nelisp-gui-pango--current-row-height display-height)
                          (nelisp-gui-pango--mode-line-run
                           (eq (car-safe row-input) :mode))
                          (nelisp-gui-pango--box-span
                           (and (eq (car-safe row-input) :mode)
                                (nelisp-gui-pango--window-band geometry))))
                      (nelisp-gui-pango-row r row (nth 0 edges) (+ (nth 1 edges) i)
                                            (emacs-redisplay-glyph-row-used row)))
                    (when (and full number-field)
                      (nelisp-gui-pango--warm-number-cell-layouts r number-field))
                    (when (eq (car-safe row-input) :mode)
                      (nelisp-gui-pango--mode-line-hover
                       r row (car (nelisp-gui-pango--window-band geometry)) y))
                    (when (and truncation-width
                               (eq (emacs-redisplay-glyph-row-direction row)
                                   'left-to-right)
                               (let* ((glyphs (emacs-redisplay-glyph-row-glyphs row))
                                      (used (emacs-redisplay-glyph-row-used row))
                                      (last (and (> used 0) (aref glyphs (1- used)))))
                                 (and (eq (emacs-redisplay-glyph-row-direction row)
                                          'left-to-right)
                                      (nelisp-gui-pango--pixel-truncation-marker-p last))))
                      (let ((nelisp-gui-pango--row-inset text-inset))
                        (nelisp-gui-pango-run
                         r "$" (emacs-redisplay-realize-face 'default) (nth 0 edges)
                         (+ (nth 1 edges) i) 1
                         (max 0 (- (- text-right text-left) truncation-width))
                         truncation-width)))
                    (let ((next-row (and (< i (1- height)) (aref rows (1+ i)))))
                      (when (and continuation-width next-row
                                 (emacs-redisplay-glyph-row-continuation-p next-row)
                                 (eq (emacs-redisplay-glyph-row-direction row)
                                     'left-to-right))
                        (let* ((marker-width
                                (nelisp-gui-pango--special-glyph-pixel-width ?\\))
                               (offset (max 0 (- (- text-right text-left) marker-width)))
                               (nelisp-gui-pango--row-inset text-inset))
                          (nelisp-gui-pango-run
                           r "\\" (emacs-redisplay-realize-face 'default) (nth 0 edges)
                           (+ (nth 1 edges) i) 1 offset marker-width))))
                    (let ((fringe-start
                           (and nelisp-gui-pango--trace-fields (float-time))))
                    (when (and (not retain-fringe)
                               (nelisp-gui-pango--row-needs-fringe-repaint-p
                                text-row mode-or-header-row number-only-damage))
                      (nelisp-gui-pango--trace-add-count 30)
                      (when (> inset 0)
			(let ((left pixel-left)
                              (right pixel-right))
			  (nelisp-gui-pango--source r '(40 52 64))
			  (nelisp-gui-pango--rect r left y inset display-height)
			  (nelisp-gui-pango--rect r (- right right-inset) y right-inset display-height)
			  (nelisp-gui-xcb-fast-call "cairo_fill" [:void :pointer] (aref r 1))
                          (nelisp-gui-pango--source r fringe-background)
			  (nelisp-gui-pango--rect r left y nelisp-gui-pango-left-fringe display-height)
			  (nelisp-gui-pango--rect r (- right nelisp-gui-pango-right-fringe) y nelisp-gui-pango-right-fringe display-height)
			  (nelisp-gui-xcb-fast-call "cairo_fill" [:void :pointer] (aref r 1)))))
		  (when (memq 'left fringe-truncation)
		    (nelisp-gui-pango--paint-left-truncation
		     r pixel-left y nelisp-gui-pango-left-fringe
		     display-height frame))
		  (when (memq 'right fringe-truncation)
		    (nelisp-gui-pango--paint-right-truncation
		     r (- pixel-right nelisp-gui-pango-right-fringe) y
		     nelisp-gui-pango-right-fringe display-height frame))
		  (when (memq 'left fringe-continuation)
		    (nelisp-gui-pango--paint-left-curly
		     r pixel-left y nelisp-gui-pango-left-fringe
		     display-height frame))
		  (when (memq 'right fringe-continuation)
		    (nelisp-gui-pango--paint-right-curly
		     r (- pixel-right nelisp-gui-pango-right-fringe) y
		     nelisp-gui-pango-right-fringe display-height frame))
                      (nelisp-gui-pango--trace-add-ms 5 fringe-start))
                      ))
                    (when number-only-damage
                      (emacs-redisplay--set-line-number-row-dirty row nil))
		  (when (or changed (not old)
                            (/= (aref old 2) nelisp-gui-pango--row-pos-delta)
                            (not (equal old-row-start row-start)))
                    ;; Hit testing needs current glyph positions, but typing does
                    ;; not query pixels. Keep the latest row until :cells requests
                    ;; it, rather than building every character's hit box per key.
                    (aset cache i
                          (if number-mode
                              (nelisp-gui-pango--row-cache-entry
                               key nelisp-gui-pango--row-pos-delta
                               (and text-row (> display-height 0)
                                    (list row edges text-inset y display-height
                                          source-offset))
                               row-start source-offset row number-field t)
                            (vector key nil nelisp-gui-pango--row-pos-delta
                                    (and text-row (> display-height 0)
                                         (list row edges text-inset y display-height
                                               source-offset))
                                    row-start source-offset)))
                    (setq nelisp-gui-pango--cells-dirty t))))
                (let ((slot (cond ((eq (car-safe row-input) :mode) 1)
                                  ((eq (car-safe row-input) :header) 2)
                                  (t 8))))
                  (nelisp-gui-pango--trace-add-ms slot row-stage-start)
                  (when (and (= slot 8) fringe-before
                             (vectorp nelisp-gui-pango--trace-fields))
                    (aset nelisp-gui-pango--trace-fields 8
                          (max 0.0
                               (- (aref nelisp-gui-pango--trace-fields 8)
                                  (- (aref nelisp-gui-pango--trace-fields 5)
                                     fringe-before))))))))))))))
    )
    (when (and window-loop-start (vectorp nelisp-gui-pango--trace-fields))
      (let* ((fields nelisp-gui-pango--trace-fields)
             (elapsed (* 1000.0 (- (float-time) window-loop-start)))
             (accounted (+ (aref fields 1) (aref fields 2)
                           (aref fields 5) (aref fields 8)
                           (aref fields 16) (aref fields 22)
                           (aref fields 25))))
        (aset fields 32 (max 0.0 (- elapsed accounted)))))
    )
    (let ((save-start (and nelisp-gui-pango--trace-fields (float-time))))
      (nelisp-gui-pango--save-matrix-fingerprints
       r (nreverse paint-fingerprints))
      (nelisp-gui-pango--trace-add-ms 17 save-start))
    ;; XCB paints from the shared matrix without calling the TUI flush path,
    ;; which normally consumes these damage bits.  Consume them here so a
    ;; later cursor-only redisplay does not repaint every row from the first
    ;; full-matrix rebuild.
    (let ((damage-start (and nelisp-gui-pango--trace-fields (float-time))))
      (dolist (w windows)
        (nelisp-gui-pango--consume-matrix-damage
         (emacs-redisplay-glyph-matrix handle w)))
      (nelisp-gui-pango--trace-add-ms 18 damage-start))
    (let ((cursor-start (and nelisp-gui-pango--trace-fields (float-time))))
      (when (and new-cursor cursor-redraw)
        (nelisp-gui-pango--draw-cursor r new-cursor (assq (car new-cursor) window-scenes) frame))
      ;; Painting an unchanged outline or bar again does not change pixels.
      (dolist (ghost ghost-cursors)
        (nelisp-gui-pango--draw-cursor r ghost (assq (car ghost) window-scenes) frame))
      (nelisp-gui-pango--trace-add-ms 9 cursor-start))
    (let ((echo-start (and nelisp-gui-pango--trace-fields (float-time))))
      (when echo-dirty
        (nelisp-gui-pango--paint-echo-area r frame))
      (nelisp-gui-pango--trace-add-ms 7 echo-start))
    (let ((scrollbar-start (and nelisp-gui-pango--trace-fields (float-time))))
      (setq scrollbar-state
            (and (fboundp 'nelisp-gui-scrollbar--bounds)
                 (mapcar (lambda (w)
                           (list (emacs-window-id w)
                                 (nelisp-gui-scrollbar--bounds w)
                                 (emacs-window-window-edges w)))
                         windows)))
      (when (and (or full
                     (not (or (equal scrollbar-state (nth 2 previous))
                              (nelisp-gui-pango--scrollbar-range-pixel-stable-p
                               scrollbar-state (nth 2 previous)))))
                 (fboundp 'nelisp-gui-scrollbar-paint))
        (nelisp-gui-scrollbar-paint r frame))
      (nelisp-gui-pango--trace-add-ms 6 scrollbar-start))
    (let ((toolbar-start (and nelisp-gui-pango--trace-fields (float-time))))
      (when (and full (fboundp 'nelisp-gui-toolbar-paint)
                 (> (emacs-frame-tool-bar-pixel-height frame) 0))
        (nelisp-gui-toolbar-paint r (emacs-frame-pixels-menu-bar-height frame)))
      (nelisp-gui-pango--trace-add-ms 3 toolbar-start))
    ;; Popup rows may overlap the toolbar strip; draw menus above toolbar
    ;; widgets so the same z-order is used by the pointer dispatcher.
    ;; Open dropdowns, popups and tooltips overlap body rows, so a partial
    ;; row repaint must redraw them on top as well.
    (let ((menu-start (and nelisp-gui-pango--trace-fields (float-time))))
      (when (and (fboundp 'nelisp-gui-menu-paint)
                 (or full
                     (and (boundp 'nelisp-gui-menu--popup) nelisp-gui-menu--popup)
                     (and (boundp 'nelisp-gui-menu--dropdowns)
                          nelisp-gui-menu--dropdowns)))
        (let ((nelisp-gui-pango--body-y-offset 0))
          (nelisp-gui-menu-paint r)))
      (nelisp-gui-pango--trace-add-ms 19 menu-start))
    (let ((tooltip-start (and nelisp-gui-pango--trace-fields (float-time))))
      (when (and (fboundp 'nelisp-gui-tooltip-paint)
                 (or full
                     (and (boundp 'nelisp-gui-tooltip--state)
                          nelisp-gui-tooltip--state)))
        (nelisp-gui-tooltip-paint r))
      (nelisp-gui-pango--trace-add-ms 20 tooltip-start))
    (let ((flush-start (and nelisp-gui-pango--trace-fields (float-time))))
      (nelisp-gui-pango--finish-paint r)
      (nelisp-gui-pango--trace-add-ms 10 flush-start))
    (let ((fingerprint
           (and new-cursor
                (emacs-redisplay-glyph-matrix-fingerprint (nth 3 new-cursor)))))
      (aset r 9 (list scene new-cursor scrollbar-state echo-state
                      mini-preflight-key paint-overlays fingerprint
                      nelisp-gui-pango--paint-colors
                      (and fingerprint
                           (nelisp-gui-pango--fingerprint-snapshot fingerprint))
                      (and new-cursor
                           (nelisp-gui-pango--edit-snapshot
                            (aref fingerprint 0))))))
    (setq nelisp-gui-pango-force-paint nil)
    (when (and (boundp 'nelisp-gui-frontend--timing) nelisp-gui-frontend--timing)
      (princ (format "GUI-DAMAGE|rows=%d|total=%d|layouts=%d|fonts=%d|\n"
                     painted total
                     (hash-table-count (aref (nelisp-gui-pango--layout-cache-state r) 0))
                     (length (delq nil (append (aref r 11) nil))))))
    (when (and nelisp-gui-pango--trace-paint-start
               (vectorp nelisp-gui-pango--trace-fields))
      (let* ((fields nelisp-gui-pango--trace-fields)
             (elapsed (* 1000.0 (- (float-time) nelisp-gui-pango--trace-paint-start)))
             (accounted (+ (aref fields 0) (aref fields 1) (aref fields 2)
                           (aref fields 3) (aref fields 4) (aref fields 5)
                           (aref fields 6) (aref fields 7) (aref fields 8)
                           (aref fields 9) (aref fields 10) (aref fields 15)
                           (aref fields 16) (aref fields 17) (aref fields 18)
                           (aref fields 19) (aref fields 20) (aref fields 22)
                           (aref fields 25))))
        (aset fields 21 (max 0.0 (- elapsed accounted)))))
    (when (and nelisp-gui-pango--trace-paint-start
               (fboundp 'emacs-redisplay--trace-finish-paint))
      (emacs-redisplay--trace-finish-paint
       (* 1000.0 (- (float-time) nelisp-gui-pango--trace-paint-start))
       nelisp-gui-pango--trace-runs-shaped nelisp-gui-pango--trace-fields))
    (setq nelisp-gui-pango--trace-paint-start nil
          nelisp-gui-pango--trace-fields nil)
    (when (fboundp 'emacs-redisplay--clear-frame-line-span-cache)
      (emacs-redisplay--clear-frame-line-span-cache))
    (aref r 4))))

(defun nelisp-gui-pango-close (r)
  "Free dependents before their native font/surface/connection owners."
  (nelisp-gui-pango--clear-layouts r)
  (nelisp-gui-pango--clear-content-layouts r)
  (nelisp-gui-pango--drop-matrix-fingerprints r)
  (when (eq r (bound-and-true-p nelisp-gui-frontend--renderer))
    (emacs-cc-image-1-canvas-release-all))
  (dolist (slot '(12 13))
    (when (and (< slot (length r)) (aref r slot))
      (nl-ffi-memory-release (if (= slot 12) (aref (aref r slot) 0) (aref r slot)))
      (aset r slot nil)))
  (dotimes (i 4)
    (when (aref (aref r 11) i)
      (nelisp-gui-xcb-call "pango_font_description_free" [:void :pointer] (aref (aref r 11) i))
      (aset (aref r 11) i nil)))
  (dolist (entry '((2 . "g_object_unref") (3 . "pango_font_description_free")
                   (1 . "cairo_destroy") (0 . "cairo_surface_destroy")))
    (when (> (aref r (car entry)) 0)
      (nelisp-gui-xcb-call (cdr entry) [:void :pointer] (aref r (car entry)))
      (aset r (car entry) 0))))

(provide 'nelisp-gui-pango)

;; Pango's number-only paint path is the first GUI hot path reached after a
;; vertical cursor move.  Register it after its functions exist; the core
;; redisplay load-time pass runs before this file is loaded.
(when (fboundp 'emacs-redisplay--precompile-hot-path-functions)
  (emacs-redisplay--precompile-hot-path-functions))
