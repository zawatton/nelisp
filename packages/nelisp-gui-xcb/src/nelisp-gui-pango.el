;;; nelisp-gui-pango.el --- Cairo/Pango consumer of shared glyph matrices -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
(require 'nelisp-gui-xcb)
(require 'emacs-redisplay)
(require 'emacs-window)
(require 'emacs-frame-pixels)
(require 'emacs-cc-fontset-1)

(declare-function ptr-read-u64 "ext:nelisp-runtime")
(declare-function ptr-write-u8 "ext:nelisp-runtime")
(declare-function ptr-write-u32 "ext:nelisp-runtime")
(declare-function ptr-write-u64 "ext:nelisp-runtime")
(defvar nelisp-gui-pango-cell-width 12)
(defvar nelisp-gui-pango-line-height 28)
(defvar nelisp-gui-pango-font-size (/ 40.0 3.0))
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
(defvar nelisp-gui-pango--body-y-offset 0
  "Physical correction from rounded window rows to exact top chrome pixels.")
(defvar nelisp-gui-pango--cells-dirty t)
(defvar nelisp-gui-pango--row-inset 0)
(defvar nelisp-gui-pango--region nil)
(defvar nelisp-gui-pango--row-pos-delta 0)
(defvar nelisp-gui-pango--row-input nil)
(defvar nelisp-gui-pango--row-cleared nil)
(defvar nelisp-gui-pango--configured nil)
(defvar nelisp-gui-pango--realized-font-size nil)
(defvar nelisp-gui-pango--color-cache nil)
(defvar nelisp-gui-pango-force-paint t)
(defvar nelisp-gui-pango-maximum-layouts 256
  "Maximum retained native run layouts for one renderer.
Run origins can disappear as faces, regions and popup contents change.
Clear the owned cache on capacity pressure; plain typing reuses its layouts.")

(defun nelisp-gui-pango--text (layout text &optional renderer)
  "Set LAYOUT's copied UTF-8 text, reusing RENDERER's owned scratch mapping."
  (let* ((bytes (encode-coding-string text 'utf-8)) (n (length bytes))
         (cache (and renderer (aref renderer 12)))
         (owner (and cache (aref cache 0))))
    (if (not renderer)
        ;; Configuration precedes renderer creation; retain transient ownership.
        (let ((o (nl-ffi-memory-cstring bytes)))
          (unwind-protect
              (nelisp-gui-xcb-call "pango_layout_set_text" [:void :pointer :pointer :sint32]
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
      (let ((p (nl-ffi-memory-address owner)) (i 0))
        ;; Validate and copy in one pass, retaining the byte-string contract.
        (while (< i n)
          (let ((byte (aref bytes i)))
            (unless (and (integerp byte) (<= 0 byte) (< byte 256))
              (error "Pango: UTF-8 encoder returned a non-byte at %d" i))
            (ptr-write-u8 p i byte))
          (setq i (1+ i)))
        (ptr-write-u8 p n 0)
        (nelisp-gui-xcb-call "pango_layout_set_text" [:void :pointer :pointer :sint32] layout p n)))))

(defun nelisp-gui-pango--font-family-runs (text &optional font-family)
  "Return TEXT's configured font families as UTF-8 byte ranges."
  (if font-family
      (list (vector font-family 0 (length (encode-coding-string text 'utf-8))))
    (let ((rules (emacs-cc-fontset-1--frame-rules (selected-frame))))
    (when rules
      (let ((i 0) (byte 0) runs)
        (while (< i (length text))
          (let* ((character (aref text i))
                 (family (emacs-cc-fontset-1--family-for-char-in-rules
                          character rules))
                 (end (+ byte (length (encode-coding-string
                                       (char-to-string character) 'utf-8)))))
            (when family
              (let ((last (car runs)))
                (if (and last (equal (aref last 0) family) (= (aref last 2) byte))
                    (aset last 2 end)
                  (push (vector family byte end) runs))))
            (setq byte end i (1+ i))))
        (nreverse runs))))))

(defun nelisp-gui-pango--set-font-family-runs (layout runs)
  "Install owned Pango font-family attributes for LAYOUT from RUNS."
  (let ((attrs (and runs
                    (nelisp-gui-xcb-call "pango_attr_list_new" [:pointer]))))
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
                  (nelisp-gui-xcb-call "pango_attribute_destroy"
                                       [:void :pointer] attr)))))
          ;; The layout retains the attribute list; unref our local owner.
          (nelisp-gui-xcb-call "pango_layout_set_attributes"
                               [:void :pointer :pointer] layout (or attrs 0)))
      (when attrs
        (nelisp-gui-xcb-call "pango_attr_list_unref" [:void :pointer] attrs)))))

(defun nelisp-gui-pango-fontset-changed (frame)
  "Request a repaint after FRAME's fontset changes."
  (when (and (or (not (fboundp 'selected-frame))
                 (eq frame (selected-frame)))
             (boundp 'nelisp-gui-pango-force-paint))
    (setq nelisp-gui-pango-force-paint t)
    (when (boundp 'nelisp-gui-frontend--paint-needed)
      (setq nelisp-gui-frontend--paint-needed t))))

(defun nelisp-gui-pango--size (layout &optional renderer)
  "Read LAYOUT size into reusable renderer storage, or a transient owner."
  (let ((o (or (and renderer (aref renderer 13)) (nl-ffi-memory-allocate 8))))
    (when renderer (aset renderer 13 o))
    (unwind-protect
        (let ((p (nl-ffi-memory-address o)))
          (nelisp-gui-xcb-call "pango_layout_get_pixel_size" [:void :pointer :pointer :pointer]
                               layout p (+ p 4))
          (cons (nl-ffi-libffi-u32 p 0) (nl-ffi-libffi-u32 p 4)))
      (unless renderer (nl-ffi-memory-release o)))))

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
(defconst nelisp-gui-pango--default-font-size (/ 40.0 3.0))
(defconst nelisp-gui-pango--system-font-schema "org.gnome.desktop.interface")
(defconst nelisp-gui-pango--system-font-key "monospace-font-name")
(defconst nelisp-gui-pango--default-foreground '(0 0 0))
(defconst nelisp-gui-pango--default-background '(255 255 255))
(defconst nelisp-gui-pango--default-cursor-color '(0 0 0))

(defun nelisp-gui-pango--frame-parameter (parameter)
  "Return PARAMETER from the selected frame or its startup alists."
  (or (and (fboundp 'frame-parameter)
           (condition-case nil (frame-parameter (selected-frame) parameter)
             (error nil)))
      (and (boundp 'initial-frame-alist)
           (cdr (assq parameter initial-frame-alist)))
      (and (boundp 'default-frame-alist)
           (cdr (assq parameter default-frame-alist)))))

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
      (if (string-match "\\`\\(.*[^ ]\\) +\\([0-9]+\\(?:\\.[0-9]+\\)?\\)\\'" font)
          (list (match-string 1 font) (string-to-number (match-string 2 font)) 'point)
        (list font nil nil)))))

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
                       (emacs-frame-selected-frame)))
           (xcb-frame (and frame
                           (fboundp 'emacs-frame-p)
                           (emacs-frame-p frame)
                           (fboundp 'emacs-frame-backend)
                           (eq (emacs-frame-backend frame) 'xcb)))
           (value (nelisp-gui-pango--frame-parameter parameter))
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
  (let* ((frame-font (nelisp-gui-pango--font-parameter
                      (nelisp-gui-pango--frame-parameter 'font)))
         (use-default-font
          (and (equal nelisp-gui-pango-font nelisp-gui-pango--default-font)
               (= nelisp-gui-pango-font-size nelisp-gui-pango--default-font-size)))
         (system-font (and (null frame-font) use-default-font
                           (nelisp-gui-pango--font-parameter
                            (nelisp-gui-pango--system-monospace-font))))
         (selected-font (or frame-font system-font)))
    (when selected-font
      (when (equal nelisp-gui-pango-font nelisp-gui-pango--default-font)
        (setq nelisp-gui-pango-font (nth 0 selected-font)))
      (when (and (nth 1 selected-font)
                 (= nelisp-gui-pango-font-size nelisp-gui-pango--default-font-size))
        ;; Keep the internal size in 96-DPI pixels.  Human-readable GNU and
        ;; GSettings font names use points; XLFD pixel sizes are already px.
        (setq nelisp-gui-pango-font-size
              (float (if (eq (nth 2 selected-font) 'point)
                         (round (* (nth 1 selected-font) (/ 4.0 3.0)))
                       (nth 1 selected-font)))))))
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
          (nelisp-gui-xcb-call "pango_font_description_set_absolute_size" [:void :pointer :double]
                               desc (* 1024.0 nelisp-gui-pango--realized-font-size))
          (nelisp-gui-xcb-call "pango_layout_set_font_description" [:void :pointer :pointer] layout desc)
          (nelisp-gui-pango--text layout "M")
          (let ((size (nelisp-gui-pango--size layout))
                (frame-width (nelisp-gui-pango--frame-parameter 'char-width))
                (frame-height (nelisp-gui-pango--frame-parameter 'char-height)))
            (setq nelisp-gui-pango-cell-width
                  (if (and (integerp frame-width) (> frame-width 0)) frame-width (car size))
                  nelisp-gui-pango-line-height
                  (if (and (integerp frame-height) (> frame-height 0)) frame-height (cdr size))
                  nelisp-gui-pango-baseline
                  (/ (nelisp-gui-xcb-call "pango_layout_get_baseline" [:sint32 :pointer] layout) 1024.0))))
      (nl-ffi-memory-release o)
      (nelisp-gui-xcb-call "pango_font_description_free" [:void :pointer] desc)
      (nelisp-gui-xcb-call "g_object_unref" [:void :pointer] layout)
      (nelisp-gui-xcb-call "g_object_unref" [:void :pointer] context)))
  (setq nelisp-gui-pango--configured t
        nelisp-gui-pango--color-cache nil))

(defvar nelisp-gui-frontend--renderer)
(defvar nelisp-gui-frontend--timing-redisplay)
(declare-function nelisp-gui-frontend--point "nelisp-gui-frontend")

(defun nelisp-gui-pango-natural-size (r text)
  "Measure a string with the same font, tabs and DPI as painting."
  (let ((layout (aref r 2)) (desc (aref r 3)))
    (nelisp-gui-xcb-call "pango_font_description_set_weight" [:void :pointer :sint32] desc 400)
    (nelisp-gui-xcb-call "pango_font_description_set_style" [:void :pointer :sint32] desc 0)
    (nelisp-gui-xcb-call "pango_layout_set_font_description" [:void :pointer :pointer] layout desc)
    (nelisp-gui-pango--text layout text r)
    (nelisp-gui-pango--size layout r)))

(defun nelisp-gui-pango-measure (r text)
  "Measure the realized grid-aligned Pango run, including fallback and tabs."
  (cons (* (emacs-frame-pixels-string-columns text emacs-redisplay-default-tab-width)
           nelisp-gui-pango-cell-width)
        nelisp-gui-pango-line-height))

(defun nelisp-gui-pango-provider (operation &rest args)
  (cond ((eq operation :measure) (nelisp-gui-pango-measure nelisp-gui-frontend--renderer (car args)))
        ((eq operation :measure-natural)
         (nelisp-gui-pango-natural-size nelisp-gui-frontend--renderer (car args)))
        ((eq operation :cells) (nelisp-gui-pango--ensure-cells nelisp-gui-frontend--renderer))
        ((eq operation :rows) (nelisp-gui-pango--ensure-rows nelisp-gui-frontend--renderer))
        ((eq operation :window-geometry)
         (nelisp-gui-pango--window-geometry (car args) (cadr args)))
        (t (error "Unknown pixel query %S" operation))))

(defun nelisp-gui-pango-open (xcb cols lines)
  "Create process-local surface/context/layout/font owners, after cold-load."
  (dolist (lib '("libcairo.so.2" "libpangocairo-1.0.so.0" "libgobject-2.0.so.0"))
    (ffi:library lib))
  (nelisp-gui-pango--publish-frame-colors)
  (unless nelisp-gui-pango--realized-font-size
    (let ((dpi (or (nelisp-gui-pango--frame-parameter 'dpi)
                   nelisp-gui-pango-dpi 96)))
      (setq nelisp-gui-pango--realized-font-size
            (* nelisp-gui-pango-font-size (/ dpi 96.0)))))
  (let ((r (vector 0 0 0 0 nil cols lines xcb
                   nil nil nil (make-vector 4 nil) nil nil)) (complete nil))
    (unwind-protect
        (progn
          (aset r 0 (nl-ffi-libffi-call "libcairo.so.2" "cairo_xcb_surface_create" :pointer
                                        '(:pointer :uint32 :pointer :sint32 :sint32)
                                        (aref xcb 0) (aref xcb 1) (aref xcb 2)
                                        (+ (* cols nelisp-gui-pango-cell-width)
                                           (max 0 (or (emacs-frame-frame-parameter
                                                       (emacs-frame-selected-frame)
                                                       'pixel-extra-width) 0)))
                                        (* lines nelisp-gui-pango-line-height)))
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

(defun nelisp-gui-pango--color (value default)
  "Translate the shared realized-face color vocabulary into Cairo channels."
  (cond
   ((and (consp value) (eq (car value) 'rgb)) (cdr value))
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

(defun nelisp-gui-pango--face-color (face attribute _frame)
  "Return FACE's effective ATTRIBUTE as Cairo RGB for the selected frame."
  (let ((value (and (fboundp 'face-attribute)
                    (condition-case nil
                        ;; This XCB renderer paints its single selected
                        ;; frame.  The shared record is not a GNU frame
                        ;; designator; nil queries that frame without changing it.
                        (face-attribute face attribute nil t)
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
  (nelisp-gui-xcb-call "cairo_set_source_rgb" [:void :pointer :double :double :double]
                       (aref r 1) (/ (nth 0 color) 255.0) (/ (nth 1 color) 255.0) (/ (nth 2 color) 255.0)))

(defun nelisp-gui-pango--rect (r x y width height)
  "Append Cairo's equivalent closed rectangle using scalar double calls.
The scalar ABI carries these two-double calls without allocating libffi
argument mappings and encoding four doubles for every row/cursor rectangle."
  (let ((cr (aref r 1)) (left (float x)) (top (float y))
        (right (float (+ x width))) (bottom (float (+ y height))))
    (nelisp-gui-xcb-call "cairo_move_to" [:void :pointer :double :double] cr left top)
    (nelisp-gui-xcb-call "cairo_line_to" [:void :pointer :double :double] cr right top)
    (nelisp-gui-xcb-call "cairo_line_to" [:void :pointer :double :double] cr right bottom)
    (nelisp-gui-xcb-call "cairo_line_to" [:void :pointer :double :double] cr left bottom)
    (nelisp-gui-xcb-call "cairo_close_path" [:void :pointer] cr)))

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
      (let ((bits (aref bitmap row)))
        (dotimes (column 8)
          (let ((pixel-x (+ origin-x column)) (pixel-y (+ origin-y row)))
            (when (and (<= x pixel-x) (< pixel-x (+ x width))
                       (<= y pixel-y) (< pixel-y (+ y height))
                       (/= 0 (logand bits (lsh 1 (- 7 column)))))
              (nelisp-gui-pango--rect r pixel-x pixel-y 1 1))))))
    (nelisp-gui-xcb-call "cairo_fill" [:void :pointer] (aref r 1))))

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
  (let ((it (nelisp-gui-xcb-call "pango_layout_get_iter" [:pointer :pointer] (or layout (aref r 2)))) (go t))
    (unwind-protect
        (while go
          (let ((run (nelisp-gui-xcb-call "pango_layout_iter_get_run_readonly" [:pointer :pointer] it)))
            (when (> run 0)
              ;; Public x86-64 PangoGlyphItem.item -> PangoItem.analysis.font.
              (let* ((item (ptr-read-u64 run 0)) (font (ptr-read-u64 item 32))
                     (desc (nelisp-gui-xcb-call "pango_font_describe" [:pointer :pointer] font)))
                (unwind-protect
                    (let ((family (nl-ffi-get-string
                                   (nelisp-gui-xcb-call "pango_font_description_get_family" [:pointer :pointer] desc))))
                      (unless (member family (aref r 4)) (aset r 4 (cons family (aref r 4)))))
                  (nelisp-gui-xcb-call "pango_font_description_free" [:void :pointer] desc)))))
          (setq go (= 1 (nelisp-gui-xcb-call "pango_layout_iter_next_run" [:sint32 :pointer] it))))
      (nelisp-gui-xcb-call "pango_layout_iter_free" [:void :pointer] it))))

(defun nelisp-gui-pango--font (r face)
  "Reuse one of four process-local font descriptions for this renderer."
  (let* ((bold (cdr (assq :bold face))) (italic (cdr (assq :italic face)))
         (index (+ (if bold 1 0) (if italic 2 0)))
         (cache (aref r 11)) (desc (aref cache index)))
    (or desc
        (let ((desc (nelisp-gui-xcb-call "pango_font_description_copy" [:pointer :pointer] (aref r 3))))
          (nelisp-gui-xcb-call "pango_font_description_set_weight" [:void :pointer :sint32]
                               desc (if bold 700 400))
          (nelisp-gui-xcb-call "pango_font_description_set_style" [:void :pointer :sint32]
                               desc (if italic 2 0))
          (aset cache index desc) desc))))

(defun nelisp-gui-pango--layout (r text face x row &optional font-family pixel-advance)
  "Keep one owned layout per run origin; reset text without recreating its context."
  (let* ((origin (cons row x))
         (family-runs (nelisp-gui-pango--font-family-runs text font-family))
         (key (list text (and (cdr (assq :bold face)) t) (and (cdr (assq :italic face)) t)
                    nelisp-gui-pango-font nelisp-gui-pango--realized-font-size nelisp-gui-pango-dpi
                    family-runs pixel-advance))
         (cell (assoc origin (aref r 10))) (old (cdr cell)))
    (when (and (not cell) (>= (length (aref r 10)) nelisp-gui-pango-maximum-layouts))
      (unless (> nelisp-gui-pango-maximum-layouts 0)
        (error "Pango layout capacity must be positive"))
      (nelisp-gui-pango--clear-layouts r))
    (if (and old (equal key (aref old 0))) old
      (let ((layout (if old (aref old 1)
                      (nelisp-gui-xcb-call "pango_layout_copy" [:pointer :pointer] (aref r 2))))
            (complete nil))
        (unwind-protect
            (progn
              (unless (and old (equal (cdr key) (cdr (aref old 0))))
                (nelisp-gui-xcb-call "pango_layout_set_font_description" [:void :pointer :pointer]
                                     layout (nelisp-gui-pango--font r face)))
              (nelisp-gui-pango--text layout text r)
              (nelisp-gui-pango--set-font-family-runs layout family-runs)
              (unless (= 0 (nelisp-gui-xcb-call "pango_layout_get_unknown_glyphs_count" [:sint32 :pointer] layout))
                (error "Pango: missing glyphs"))
              ;; Pango's generic monospace covers printable ASCII. Custom fonts
              ;; may fall back even within ASCII, so inspect their changed runs.
              (unless (and old (equal nelisp-gui-pango-font nelisp-gui-pango--default-font)
                           (equal (cdr key) (cdr (aref old 0)))
                           (not (string-match "[^ -~]" text))
                           (not (string-match "[^ -~]" (car (aref old 0)))))
                (nelisp-gui-pango--families r layout))
              (let ((entry (vector key layout
                                   (/ (nelisp-gui-xcb-call "pango_layout_get_baseline" [:sint32 :pointer] layout) 1024.0)
                                   (car (nelisp-gui-pango--size layout r))
                                   (or pixel-advance
                                       (* nelisp-gui-pango-cell-width
                                          (if (string-match "[^ -~]" text)
                                              (emacs-frame-pixels-string-columns text emacs-redisplay-default-tab-width)
                                            (length text)))))))
                (if cell (setcdr cell entry)
                  (aset r 10 (cons (cons origin entry) (aref r 10))))
                (setq complete t) entry))
          ;; An old layout remains owned by its cache cell even on failure.
          (unless (or complete old)
            (nelisp-gui-xcb-call "g_object_unref" [:void :pointer] layout)))))))

(defun nelisp-gui-pango--clear-layouts (r)
  "Release row layouts before clearing their process-local cache."
  (dolist (cell (aref r 10))
    (nelisp-gui-xcb-call "g_object_unref" [:void :pointer] (aref (cdr cell) 1)))
  (aset r 10 nil))

(defun nelisp-gui-pango-run (r text face col row cells
                              &optional pixel-offset pixel-advance font-family)
  "Paint TEXT at the shared grid origin, clipped to the shared advance CELLS."
  (let* ((cr (aref r 1))
         (x (+ nelisp-gui-pango--row-inset (* col nelisp-gui-pango-cell-width)
               (or pixel-offset 0)))
         (y (+ (* row nelisp-gui-pango-line-height)
               nelisp-gui-pango--body-y-offset))
         (width (or pixel-advance (* cells nelisp-gui-pango-cell-width)))
         (fg (nelisp-gui-pango--color
              (cdr (assq :foreground face))
              (nelisp-gui-pango--configured-color
               'foreground-color nelisp-gui-pango-foreground
               nelisp-gui-pango--default-foreground)))
         (bg (nelisp-gui-pango--color
              (cdr (assq :background face))
              (nelisp-gui-pango--configured-color
               'background-color nelisp-gui-pango-background
               nelisp-gui-pango--default-background)))
         (entry (nelisp-gui-pango--layout r text face x row font-family pixel-advance))
         (layout (aref entry 1)))
    (progn
      (when (cdr (assq :reverse face)) (let ((temp fg)) (setq fg bg bg temp)))
      (nelisp-gui-xcb-call "cairo_save" [:void :pointer] cr)
      (nelisp-gui-pango--rect r x y width nelisp-gui-pango-line-height)
      (nelisp-gui-xcb-call "cairo_clip" [:void :pointer] cr)
      ;; The row painter already cleared this background.
      (unless (and nelisp-gui-pango--row-cleared
                   (equal bg (nelisp-gui-pango--configured-color
                              'background-color nelisp-gui-pango-background
                              nelisp-gui-pango--default-background)))
        (nelisp-gui-pango--source r bg)
        (nelisp-gui-xcb-call "cairo_paint" [:void :pointer] cr))
      (nelisp-gui-pango--source r fg)
      ;; Baseline is aligned across fonts, rather than each fallback top edge.
      (let* ((baseline (aref entry 2))
             (natural (aref entry 3))
             (advance (aref entry 4)))
        ;; Fallback fonts can have another natural advance. Align the
        ;; shaped run to the shared logical cells instead of clipping it.
        (nelisp-gui-xcb-call "cairo_translate" [:void :pointer :double :double]
                             cr (float x) (float y))
        (when (and (> natural 0) (> advance 0) (/= natural advance))
          (nelisp-gui-xcb-call "cairo_scale" [:void :pointer :double :double]
                               cr (/ (float advance) natural) 1.0))
        (nelisp-gui-xcb-call "cairo_move_to" [:void :pointer :double :double]
                             cr 0.0 (- nelisp-gui-pango-baseline baseline)))
      (nelisp-gui-xcb-call "pango_cairo_show_layout" [:void :pointer :pointer] cr layout)
      (when (cdr (assq :underline face))
        (nelisp-gui-pango--rect r 0 (+ nelisp-gui-pango-baseline 2) width 1)
        (nelisp-gui-xcb-call "cairo_fill" [:void :pointer] cr))
      (nelisp-gui-xcb-call "cairo_restore" [:void :pointer] cr))))

(defun nelisp-gui-pango-glyph-text (glyph)
  (apply #'string (cons (emacs-redisplay-glyph-char glyph)
                        (emacs-redisplay-glyph-composition glyph))))

(defun nelisp-gui-pango-glyph-face (glyph)
  "Choose painting colors from shared face and shared active region state."
  (let* ((face (and glyph (emacs-redisplay-glyph-realized-face glyph)))
         (pos (and glyph (emacs-redisplay-glyph-buf-pos glyph)
                   (+ nelisp-gui-pango--row-pos-delta (emacs-redisplay-glyph-buf-pos glyph))))
         (region nelisp-gui-pango--region))
    (if (and pos region (>= pos (car region)) (< pos (cdr region)))
        (cons '(:background rgb 64 80 100) (assq-delete-all :background (copy-sequence face)))
      face)))

(defun nelisp-gui-pango-row (r glyph-row left top width)
  "Consume the full shared matrix's cell/face/width data without editor layout."
  (let* ((input nelisp-gui-pango--row-input)
         (source (and (eq (car-safe input) :source) (= (nth 2 input) 0) (nth 1 input)))
         (text (and source (null (nth 6 source)) (null (nth 7 source))
                    (null nelisp-gui-pango--region) (car source)))
         (glyphs (emacs-redisplay-glyph-row-glyphs glyph-row))
         (used (emacs-redisplay-glyph-row-used glyph-row))
         (last (and (> used 0) (aref glyphs (1- used))))
         (content-width
          (if (and (eq (emacs-redisplay-glyph-row-direction glyph-row)
                       'left-to-right)
                   (nelisp-gui-pango--pixel-truncation-marker-p last))
              (1- width)
            width))
         (metric-row (let ((i 0) (found nil))
                       (while (and (< i content-width) (not found))
                         (let* ((glyph (aref glyphs i))
                                (span (if glyph (max 1 (emacs-redisplay-glyph-width glyph)) 1))
                                (advance (and glyph
                                              (emacs-redisplay-glyph-pixel-advance glyph)))
                                (family (and glyph
                                             (emacs-redisplay-glyph-pixel-family glyph))))
                           (when (and advance
                                      (or (/= advance (* span nelisp-gui-pango-cell-width))
                                          (and family
                                               (not (equal family nelisp-gui-pango-font)))))
                             (setq found t)))
                         (setq i (1+ i)))
                       found)))
    (cond
     ((and text (= (length text) content-width) (not metric-row)
           (not (string-match "[^ -~]" text)))
        (when (> width 0) (nelisp-gui-pango-run r text nil left top width)))
     (metric-row
      ;; Matrix glyphs are already in visual order; preserve that sequence and
      ;; advance each XCB paint origin by the same realized metric used by wrap.
      (let ((i 0) (pixel-offset 0))
        (while (< i content-width)
          (let* ((glyph (aref glyphs i))
                 (span (if glyph (max 1 (emacs-redisplay-glyph-width glyph)) 1))
                 (advance (and glyph (emacs-redisplay-glyph-pixel-advance glyph)))
                 (pixel-width (or advance (* span nelisp-gui-pango-cell-width))))
            (when glyph
              (nelisp-gui-pango-run
               r (nelisp-gui-pango-glyph-text glyph)
               (nelisp-gui-pango-glyph-face glyph) left top span
               pixel-offset pixel-width
               (emacs-redisplay-glyph-pixel-family glyph)))
            (setq pixel-offset (+ pixel-offset pixel-width)
                  i (+ i span))))))
     (t
      (let ((i 0))
        (while (< i content-width)
          (let* ((g (aref glyphs i))
                 (face (nelisp-gui-pango-glyph-face g))
                 (advance (if g (emacs-redisplay-glyph-width g) 1))
                 (start i) (chars nil))
            (if (or (> advance 1) (and g (emacs-redisplay-glyph-composition g)))
                (progn
                  (nelisp-gui-pango-run r (nelisp-gui-pango-glyph-text g)
                                        face (+ left i) top advance)
                  (setq i (+ i advance)))
              (while (and (< i content-width)
                          (let ((next (aref glyphs i)))
                            (and (or (null next) (and (= 1 (emacs-redisplay-glyph-width next))
                                                      (null (emacs-redisplay-glyph-composition next))))
                                 (equal face (nelisp-gui-pango-glyph-face next)))))
                (let ((next (aref glyphs i)))
                  (push (if next (emacs-redisplay-glyph-char next) ?\s) chars))
                (setq i (1+ i)))
              (when (> i start)
                (nelisp-gui-pango-run r (apply #'string (nreverse chars)) face
                                      (+ left start) top (- i start)))))))))))

(defun nelisp-gui-pango--collect-window-boxes (node left right &optional realized)
  "Return physical X boxes for NODE and its descendants within LEFT..RIGHT."
  (if (emacs-window-leaf-p node)
      (list (list node left right))
    (let* ((children (emacs-window-children node))
           (horizontal (eq (emacs-window-direction node) 'horizontal))
           (span (- right left))
           (total (max 1 (if horizontal (emacs-window-total-cols node)
                           (emacs-window-total-lines node))))
           (remaining span)
           (offset 0)
           (rest children)
           (boxes nil))
      (while rest
        (let* ((child (car rest))
               (units (if horizontal (emacs-window-total-cols child)
                        (emacs-window-total-lines child)))
               (extent
                (if (cdr rest)
                    (or (and horizontal realized
                             (emacs-window-window-parameter
                              child 'emacs-window--realized-pixel-width))
                        (floor (* span units) total))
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
         (root (let ((node window))
                 (while (emacs-window-parent node)
                   (setq node (emacs-window-parent node)))
                 node))
         (realized
          (and (equal (emacs-window-window-parameter
                       root 'emacs-window--realized-layout)
                      (list frame-width cell-width))
               (emacs-window--realized-pixel-layout-valid-p root)))
         (boxes (nelisp-gui-pango--collect-window-boxes
                 root 0 frame-width realized))
         (side (emacs-frame-frame-parameter frame 'vertical-scroll-bars))
         ;; GNU reserves the scroll-bar column in the minibuffer window too
         ;; (blank there; `window-scroll-bars' and `window-body-width' of
         ;; the minibuffer equal a body window's), so the echo area and
         ;; minibuffer wrap at the same column as other windows.
         (scrollbar-width
          (if (memq side '(left right))
              (max 0 (or (and (fboundp 'nelisp-gui-scrollbar-width)
                              (nelisp-gui-scrollbar-width)) 0))
            0)))
    (let* ((box (cdr (assq window
                           (mapcar (lambda (entry) (cons (car entry) (cdr entry)))
                                   boxes))))
           (box-left (or (car box) 0))
           (box-right (or (cadr box) frame-width))
           (bar-left (if (eq side 'left) scrollbar-width 0))
           (bar-right (if (eq side 'right) scrollbar-width 0))
           (left (+ box-left bar-left))
           (right (- box-right bar-right))
           (bar-x (cond ((eq side 'left) box-left)
                        ((eq side 'right) right)
                        (t right)))
           (margin (* nelisp-gui-pango-margin cell-width))
           (text-left (+ left nelisp-gui-pango-left-fringe margin))
           (text-right (- right nelisp-gui-pango-right-fringe margin)))
      (list :left left :right right :top top-pixels :bottom bottom-pixels
            :box-left box-left :box-right box-right
            :text-left text-left :text-right text-right
            :grid-origin (- text-left (* left-column cell-width))
            :scrollbar-x bar-x :scrollbar-width scrollbar-width))))

;;; GNU font queries for the XCB frame.  The batch providers answer for a
;;; text terminal ("Window system frame should be used"); GNU code such as
;;; `window-font-width' (used by isearch through `window-max-chars-per-line')
;;; needs the realized default font of a window-system frame.

(defvar nelisp-gui-pango--native-face-font nil)
(defvar nelisp-gui-pango--native-font-info nil)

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

(defun nelisp-gui-pango-font-name ()
  "Return an XLFD name for the realized default font, as GNU's `face-font'."
  (format "-*-%s-regular-normal-normal-*-%d-*-*-*-m-0-iso10646-1"
          nelisp-gui-pango-font
          (round (or (and (boundp 'nelisp-gui-pango--realized-font-size)
                          nelisp-gui-pango--realized-font-size)
                     nelisp-gui-pango-font-size))))

(defun nelisp-gui-pango--face-font (face &optional frame character)
  "GNU `face-font' for the XCB frame; delegate elsewhere."
  (if (and (nelisp-gui-pango--gui-frame-p frame)
           (functionp nelisp-gui-pango--native-face-font))
      ;; The provider validates FACE (signalling like GNU) and answers a
      ;; face-specific font when it knows one; only its nil answer is
      ;; replaced by the realized default font.
      (or (funcall nelisp-gui-pango--native-face-font face frame character)
          (nelisp-gui-pango-font-name))
    (funcall nelisp-gui-pango--native-face-font face frame character)))

(defun nelisp-gui-pango--font-info (name &optional frame)
  "GNU `font-info' for fonts of the XCB frame; delegate elsewhere.
The vector follows font.c: [OPENED-NAME FULL-NAME SIZE HEIGHT
BASELINE-OFFSET RELATIVE-COMPOSE DEFAULT-ASCENT MAX-WIDTH ASCENT DESCENT
SPACE-WIDTH AVERAGE-WIDTH FILENAME CAPABILITY]."
  (if (and (stringp name) (nelisp-gui-pango--gui-frame-p frame)
           (equal name (nelisp-gui-pango-font-name)))
      ;; Only the realized default font is answered here; the provider
      ;; keeps every other name (nil for an unknown font, as font.c).
      (let* ((height nelisp-gui-pango-line-height)
             (ascent (min height (max 0 (round nelisp-gui-pango-baseline))))
             (width nelisp-gui-pango-cell-width)
             (size (round (or (and (boundp 'nelisp-gui-pango--realized-font-size)
                                   nelisp-gui-pango--realized-font-size)
                              nelisp-gui-pango-font-size))))
        (vector name name size height 0 0 0 width ascent (- height ascent)
                width width nil (list 'opentype)))
    (if (and (stringp name) (nelisp-gui-pango--gui-frame-p frame))
        ;; Another font name on the XCB frame: the provider's answer, or
        ;; nil for a font it cannot open, as font.c returns.
        (ignore-errors (funcall nelisp-gui-pango--native-font-info name frame))
      (funcall nelisp-gui-pango--native-font-info name frame))))

(defvar nelisp-gui-pango--native-window-fringes nil)

(defun nelisp-gui-pango--window-fringes (&optional window)
  "GNU `window-fringes' for XCB windows: the realized fringe widths.
A width the provider reports for the window itself (a positive number)
is kept; only an unset (nil or 0) width becomes the frame's realized one."
  (let ((result (funcall nelisp-gui-pango--native-window-fringes window)))
    (if (nelisp-gui-pango--gui-frame-p
         (ignore-errors (window-frame (or window (selected-window)))))
        (list (if (and (integerp (nth 0 result)) (> (nth 0 result) 0))
                  (nth 0 result) nelisp-gui-pango-left-fringe)
              (if (and (integerp (nth 1 result)) (> (nth 1 result) 0))
                  (nth 1 result) nelisp-gui-pango-right-fringe)
              (nth 2 result) (nth 3 result))
      result)))

(defun nelisp-gui-pango-install-font-queries ()
  "Answer font and fringe queries for the XCB frame as GNU does, once."
  (unless (eq (symbol-function 'window-fringes) #'nelisp-gui-pango--window-fringes)
    (setq nelisp-gui-pango--native-window-fringes (symbol-function 'window-fringes))
    (defalias 'window-fringes #'nelisp-gui-pango--window-fringes))
  (unless (eq (symbol-function 'face-font) #'nelisp-gui-pango--face-font)
    (setq nelisp-gui-pango--native-face-font (symbol-function 'face-font))
    (defalias 'face-font #'nelisp-gui-pango--face-font))
  (unless (eq (symbol-function 'font-info) #'nelisp-gui-pango--font-info)
    (setq nelisp-gui-pango--native-font-info (symbol-function 'font-info))
    (defalias 'font-info #'nelisp-gui-pango--font-info)))

(defun nelisp-gui-pango--window-band (geometry)
  "Return (LEFT . RIGHT) pixels of a window's full width, scroll bar included."
  (let ((left (plist-get geometry :left))
        (right (plist-get geometry :right))
        (bar-x (plist-get geometry :scrollbar-x))
        (bar-width (or (plist-get geometry :scrollbar-width) 0)))
    (if (and bar-x (> bar-width 0))
        (cons (min left bar-x) (max right (+ bar-x bar-width)))
      (cons left right))))

(defun nelisp-gui-pango--echo-rows (text columns &optional pixel-capacity)
  "Wrap TEXT into rows of COLUMNS display cells and PIXEL-CAPACITY."
  (let ((rows nil) (row "") (used 0) (pixel-used 0)
        (columns (max 1 columns)))
    (dolist (char (string-to-list text))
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
          (setq row (concat row (string char))
                used (+ used advance)
                pixel-used (+ pixel-used pixel-advance)))))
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
        (nelisp-gui-xcb-call "cairo_fill" [:void :pointer] (aref r 1))
        (let ((nelisp-gui-pango--row-inset (plist-get geometry :text-left)))
          (cl-loop for line in rows for row-index from 0 do
                   (let ((nelisp-gui-pango--body-y-offset
                          (+ top (* row-index nelisp-gui-pango-line-height))))
                     (nelisp-gui-pango-run r (substring-no-properties line)
                                           nil 0 0 columns))))))))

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
    (pixel-width truncate-p no-special-glyphs)
  "Return usable text pixels matching Pango's row continuation reserve."
  (max 1 (- pixel-width
            (or (nelisp-gui-pango--continuation-width
                 truncate-p no-special-glyphs)
                0))))

(defun nelisp-gui-pango--mini-preflight-pixel-width
    (pixel-width active will-wrap no-special-glyphs)
  "Return mini preflight capacity matching active and echo-area painting."
  (if active
      (nelisp-gui-pango--pixel-row-capacity
       pixel-width (not will-wrap) no-special-glyphs)
    pixel-width))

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
                       (delta (emacs-redisplay-glyph-row-pos-delta row))
                       (start (emacs-redisplay-glyph-row-start-pos row))
                       (frame (emacs-frame-selected-frame))
                       (geometry (nelisp-gui-pango--window-geometry w frame))
                       (text-left (plist-get geometry :text-left))
                       (text-right (plist-get geometry :text-right))
                       (y (emacs-frame-pixels-body-y (+ (nth 1 edges) i)))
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
                                    nelisp-gui-pango-line-height col i (nelisp-gui-pango-glyph-text g)
                                    (- (+ pos delta) start)) cells))
                      (setq col (+ col advance))))
                  (aset entry 1 (nreverse cells)) (aset entry 3 nil)
                  (let ((metadata (and start
                                       (list w (+ start delta) y
                                             nelisp-gui-pango-line-height i used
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

(defun nelisp-gui-pango-paint (r handle)
  "Paint only damaged matrix rows, restoring old and new cursor rows.
The per-row cell maps survive unchanged paints and their positions shift
lazily with shared glyph rows.  Expose/resize and menu changes force repaint."
  (nelisp-gui-xcb-check (aref r 7))
  (let ((emacs-redisplay--pixel-cell-width nelisp-gui-pango-cell-width))
   (let* ((mini (and (boundp 'emacs-minibuffer--window)
                    emacs-minibuffer--window))
         (frame (emacs-frame-selected-frame))
         (geometry (and mini
                        (nelisp-gui-pango--window-geometry
                         mini frame)))
         (text-pixels (and geometry
                           (- (plist-get geometry :text-right)
                              (plist-get geometry :text-left))))
         (text-width (and text-pixels
                          (max 1 (/ text-pixels nelisp-gui-pango-cell-width))))
         (buffer (and mini (emacs-window-window-buffer mini)))
         (active (and (boundp 'emacs-minibuffer--depth)
                      (> emacs-minibuffer--depth 0)))
         (text (cond (active (emacs-redisplay--buffer-string buffer))
                     ((and (boundp 'emacs-special-buffers-echo-message)
                           (stringp emacs-special-buffers-echo-message))
                      emacs-special-buffers-echo-message)
                     (t "")))
         (no-special-glyphs (and (fboundp 'frame-parameter)
                                 (frame-parameter frame 'no-special-glyphs)))
         (will-wrap (and active
                         (boundp 'resize-mini-windows) resize-mini-windows
                         t))
         (pixel-width (and text-pixels
                           (nelisp-gui-pango--mini-preflight-pixel-width
                            text-pixels active will-wrap no-special-glyphs))))
     (emacs-redisplay--resize-mini-window-before-display
      text-width pixel-width)))
  (let* ((frame (emacs-frame-selected-frame))
         (nelisp-gui-pango--body-y-offset
          (emacs-frame-pixels-body-y 0 frame))
         (fringe-background (nelisp-gui-pango--fringe-background frame))
         (windows (emacs-window-window-list))
         (scene (list (mapcar (lambda (w)
                                (list w (emacs-window-window-edges w)
                                      (nelisp-gui-pango--window-geometry w frame)))
                              windows)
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
                              (nelisp-gui-scrollbar-width)))))
         (previous (aref r 9))
         (full (or nelisp-gui-pango-force-paint (not (equal scene (car previous)))))
         (old-cursor (cadr previous))
         (selected (emacs-window-selected-window))
         (painted 0) (total 0) (new-cursor nil))
    (when full
      (setq nelisp-gui-pango--cells-dirty t)
      (aset r 8 nil)
      (nelisp-gui-pango--clear-layouts r)
      (nelisp-gui-pango--source r nelisp-gui-pango-background)
      (nelisp-gui-xcb-call "cairo_paint" [:void :pointer] (aref r 1)))
    (dolist (w windows)
      (when (emacs-window-leaf-p w)
        (let* ((geometry (nelisp-gui-pango--window-geometry w frame))
               (buffer (emacs-window-window-buffer w))
               (truncate-p
                (nelisp-gui-pango--window-truncate-lines-p w buffer))
               (no-special-glyphs (and (fboundp 'frame-parameter)
                                       (frame-parameter frame 'no-special-glyphs)))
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
                 truncate-p no-special-glyphs))
               (m (let ((emacs-redisplay--pixel-cell-width nelisp-gui-pango-cell-width)
                        (emacs-redisplay--pixel-row-capacity pixel-row-capacity)
                        (emacs-redisplay--pixel-truncation-width truncation-width)
                        (emacs-redisplay--pixel-left-fringe-hidden
                         (= nelisp-gui-pango-left-fringe 0))
                        (emacs-redisplay--pixel-right-fringe-hidden
                         (= nelisp-gui-pango-right-fringe 0))
                        (emacs-redisplay--pixel-truncation-glyph
                         (and truncate-p t)))
                    (let ((start (and (boundp 'nelisp-gui-frontend--timing)
                                      nelisp-gui-frontend--timing (float-time))))
                      (prog1 (emacs-redisplay-redisplay-window handle w)
                        (when start
                          (setq nelisp-gui-frontend--timing-redisplay
                                (+ nelisp-gui-frontend--timing-redisplay (- (float-time) start))))))))
               (edges (emacs-window-window-edges w))
               (pixel-left (plist-get geometry :left))
               (pixel-right (plist-get geometry :right))
               (rows (emacs-redisplay-glyph-matrix-rows m))
               (height (emacs-redisplay-glyph-matrix-height m))
               (width (emacs-redisplay-glyph-matrix-width m))
               (inputs (emacs-redisplay-glyph-matrix-line-cache m))
               (dirty (emacs-redisplay-glyph-matrix-dirty-set m))
               (cursor (and (eq w selected)
                            (let ((point (if (eq (current-buffer)
                                                (emacs-window-window-buffer w))
                                             (point)
                                           (emacs-window-window-point w))))
                              (if (and point
                                       (fboundp 'emacs-redisplay--visual-cursor-for-point))
                                  (emacs-redisplay--visual-cursor-for-point m point)
                                (emacs-redisplay-glyph-matrix-cursor m)))))
               (cached-window (assq (emacs-window-id w) (aref r 8)))
               (cache (or (cdr cached-window)
                          (make-vector (emacs-redisplay-glyph-matrix-height m) nil)))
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
                           (and mark (cons (min point mark) (max point mark)))))))
          (unless cached-window
            (aset r 8 (cons (cons (emacs-window-id w) cache) (aref r 8))))
          (when cursor (setq new-cursor (list w (car cursor) cursor m)))
          (emacs-window-set-window-parameter w 'text-pixel-inset text-inset)
          (setq total (+ total height))
          (dotimes (i height)
            (let* ((row (aref rows i)) (old (aref cache i))
                   (next-row (and (< i (1- height)) (aref rows (1+ i))))
                   (fringe-truncation
                    (and truncate-p (not no-special-glyphs)
                         (nelisp-gui-pango--truncation-indicator-side
                          row indicator-map nelisp-gui-pango-left-fringe
                          nelisp-gui-pango-right-fringe)))
                   ;; GNU marks both ends of a continued line: the row
                   ;; that continues gets the arrow at its end side, the
                   ;; row that continues it the arrow at its start side
                   ;; (left/right swap for right-to-left rows).
                   (fringe-continuation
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
                           sides)))
                   (old-key (and old (aref old 0))))
              ;; A matrix damage bit plus the semantic input/region/position
              ;; proves that neither pixels nor the hit map changed. Avoid
              ;; reconstructing run keys and cell maps for every unchanged row.
              (if (and (not full) old (not (aref dirty i))
                       (equal (aref inputs i) (car (aref old 0)))
                       (or (null (aref inputs i))
                           (and (equal region (nth 2 (aref old 0)))
                                (= (emacs-redisplay-glyph-row-pos-delta row) (aref old 2))))
                       (equal fringe-continuation (nth 3 old-key))
                       (equal fringe-truncation (nth 4 old-key))
                       (not (and old-cursor (eq w (car old-cursor)) (= i (cadr old-cursor))))
                       (not (and cursor (= i (car cursor)))))
                  nil
		(let* ((row (aref rows i)) (_glyphs (emacs-redisplay-glyph-row-glyphs row))
                       (row-input (aref inputs i))
                       (mode-or-header-row (memq (car-safe row-input) '(:mode :header)))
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
                       (nelisp-gui-pango--row-cleared t)
                       (y (emacs-frame-pixels-body-y (+ (nth 1 edges) i) frame))
                       (key (list (aref (emacs-redisplay-glyph-matrix-line-cache m) i)
			  (emacs-redisplay-glyph-row-hash row) region fringe-continuation
                          fringe-truncation))
                       (old (aref cache i))
                       (changed (not (and old (equal key (aref old 0)))))
                       (damage (or full changed
				   (and old-cursor (eq w (car old-cursor)) (= i (cadr old-cursor)))
				   (and cursor (= i (car cursor)))))
                       )
		  (when damage
                    (setq painted (1+ painted))
                    ;; Clear the complete row to erase removed text and cursor.
                    (nelisp-gui-pango--source
                     r (nelisp-gui-pango--configured-color
                        'background-color nelisp-gui-pango-background
                        nelisp-gui-pango--default-background))
                    (nelisp-gui-pango--rect r pixel-left y
                                            (- pixel-right pixel-left)
                                            nelisp-gui-pango-line-height)
                    (nelisp-gui-xcb-call "cairo_fill" [:void :pointer] (aref r 1))
                    (when mode-or-header-row
                      ;; Use the realized face the row's glyphs are drawn
                      ;; with, so the band and the text share one colour.
                      (let ((band (nelisp-gui-pango--color
                                   (cdr (assq :background
                                              (emacs-redisplay-realize-face
                                               (cond ((eq (car-safe row-input) :header)
                                                      'header-line)
                                                     ((eq w selected) 'mode-line)
                                                     (t 'mode-line-inactive)))))
                                   nil)))
                        (when band
                          (nelisp-gui-pango--source r band)
                          (let ((span (nelisp-gui-pango--window-band geometry)))
                            (nelisp-gui-pango--rect
                             r (car span) y (- (cdr span) (car span))
                             nelisp-gui-pango-line-height))
                          (nelisp-gui-xcb-call "cairo_fill" [:void :pointer]
                                               (aref r 1)))))
                    (nelisp-gui-pango-row r row (nth 0 edges) (+ (nth 1 edges) i)
					  (emacs-redisplay-glyph-row-used row))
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
                    (when (and text-row (not mode-or-header-row))
                      (when (> inset 0)
			(let ((left pixel-left)
                              (right pixel-right))
			  (nelisp-gui-pango--source r '(40 52 64))
			  (nelisp-gui-pango--rect r left y inset nelisp-gui-pango-line-height)
			  (nelisp-gui-pango--rect r (- right right-inset) y right-inset nelisp-gui-pango-line-height)
			  (nelisp-gui-xcb-call "cairo_fill" [:void :pointer] (aref r 1))
                          (nelisp-gui-pango--source r fringe-background)
			  (nelisp-gui-pango--rect r left y nelisp-gui-pango-left-fringe nelisp-gui-pango-line-height)
			  (nelisp-gui-pango--rect r (- right nelisp-gui-pango-right-fringe) y nelisp-gui-pango-right-fringe nelisp-gui-pango-line-height)
			  (nelisp-gui-xcb-call "cairo_fill" [:void :pointer] (aref r 1))))))
		  (when (memq 'left fringe-truncation)
		    (nelisp-gui-pango--paint-left-truncation
		     r pixel-left y nelisp-gui-pango-left-fringe
		     nelisp-gui-pango-line-height frame))
		  (when (memq 'right fringe-truncation)
		    (nelisp-gui-pango--paint-right-truncation
		     r (- pixel-right nelisp-gui-pango-right-fringe) y
		     nelisp-gui-pango-right-fringe nelisp-gui-pango-line-height frame))
		  (when (memq 'left fringe-continuation)
		    (nelisp-gui-pango--paint-left-curly
		     r pixel-left y nelisp-gui-pango-left-fringe
		     nelisp-gui-pango-line-height frame))
		  (when (memq 'right fringe-continuation)
		    (nelisp-gui-pango--paint-right-curly
		     r (- pixel-right nelisp-gui-pango-right-fringe) y
		     nelisp-gui-pango-right-fringe nelisp-gui-pango-line-height frame))
		  (when (or changed (not old)
                            (/= (aref old 2) nelisp-gui-pango--row-pos-delta))
                    ;; Hit testing needs current glyph positions, but typing does
                    ;; not query pixels. Keep the latest row until :cells requests
                    ;; it, rather than building every character's hit box per key.
                    (aset cache i (vector key nil nelisp-gui-pango--row-pos-delta
					  (and text-row (list row edges text-inset))))
                    (setq nelisp-gui-pango--cells-dirty t)))))))))
    (when new-cursor
      (let* ((w (car new-cursor)) (cursor (nth 2 new-cursor))
             (m (nth 3 new-cursor))
             (cursor-row (aref (emacs-redisplay-glyph-matrix-rows m)
                               (car cursor)))
             (edges (emacs-window-window-edges w))
             (geometry (nelisp-gui-pango--window-geometry w frame)))
        (nelisp-gui-pango--source
         r (nelisp-gui-pango--configured-color
            'cursor-color nelisp-gui-pango-cursor-color
            nelisp-gui-pango--default-cursor-color))
        (nelisp-gui-pango--rect
         r (+ (plist-get geometry :text-left)
              (if (fboundp 'emacs-redisplay-glyph-row-pixel-offset)
                  (emacs-redisplay-glyph-row-pixel-offset
                   cursor-row (cdr cursor) nelisp-gui-pango-cell-width)
                (* (cdr cursor) nelisp-gui-pango-cell-width)))
                                (emacs-frame-pixels-body-y
                                 (+ (nth 1 edges) (car cursor)) frame)
                                2 nelisp-gui-pango-line-height)
        (nelisp-gui-xcb-call "cairo_fill" [:void :pointer] (aref r 1))))
    (nelisp-gui-pango--paint-echo-area r frame)
    (when (fboundp 'nelisp-gui-scrollbar-paint)
      (nelisp-gui-scrollbar-paint r frame))
    (when (fboundp 'nelisp-gui-toolbar-paint)
      (nelisp-gui-toolbar-paint r (emacs-frame-pixels-menu-bar-height frame)))
    ;; Popup rows may overlap the toolbar strip; draw menus above toolbar
    ;; widgets so the same z-order is used by the pointer dispatcher.
    (when (fboundp 'nelisp-gui-menu-paint)
      (let ((nelisp-gui-pango--body-y-offset 0))
        (nelisp-gui-menu-paint r)))
    (when (fboundp 'nelisp-gui-tooltip-paint)
      (nelisp-gui-tooltip-paint r))
    (nelisp-gui-xcb-call "cairo_surface_flush" [:void :pointer] (aref r 0))
    (unless (= 0 (nelisp-gui-xcb-call "cairo_status" [:sint32 :pointer] (aref r 1))) (error "Cairo paint error"))
    (nelisp-gui-xcb-call "xcb_flush" [:sint32 :pointer] (aref (aref r 7) 0))
    (nelisp-gui-xcb-check (aref r 7))
    (aset r 9 (list scene new-cursor))
    (setq nelisp-gui-pango-force-paint nil)
    (when (and (boundp 'nelisp-gui-frontend--timing) nelisp-gui-frontend--timing)
      (princ (format "GUI-DAMAGE|rows=%d|total=%d|layouts=%d|fonts=%d|\n"
                     painted total (length (aref r 10)) (length (delq nil (append (aref r 11) nil))))))
    (aref r 4)))

(defun nelisp-gui-pango-close (r)
  "Free dependents before their native font/surface/connection owners."
  (nelisp-gui-pango--clear-layouts r)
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
