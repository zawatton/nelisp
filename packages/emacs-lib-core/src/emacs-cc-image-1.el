;;; emacs-cc-image-1.el --- image C-core compatibility -*- lexical-binding: t; -*-
(defun emacs-cc-image-1--valid-spec-p (spec)
  "Return non-nil when SPEC has the shape of a supported image spec."
  (and (consp spec) (eq (car spec) 'image)
       (let ((tail (cdr spec)) (type nil) (valid t))
         (while (and tail valid)
           (if (and (consp tail) (keywordp (car tail)) (consp (cdr tail)))
               (progn (when (eq (car tail) :type) (setq type (cadr tail)))
                      (setq tail (cddr tail)))
             (setq valid nil)))
         (and valid (or (memq type '(png jpeg gif tiff xpm svg pbm
                                        imagemagick postscript))
                        (and (eq type 'canvas)
                             (emacs-cc-image-1--canvas-parse spec)
                             t))))))
(defun emacs-cc-image-1--display-error ()
  (signal 'error '("Window system frame should be used")))
;;; Canvas images.  Geometry and validity follow image.c of GNU Emacs 32.
;; Not supported: :width, :height, :max-width, :max-height, :rotation,
;; :flip, :crop, :relief, :conversion, :mask, :transform-smoothing, :map,
;; :pointer and slices.  `canvas_data' of dynamic modules is absent.

(declare-function nl-ffi-memory-allocate "nl-ffi-memory" (byte-count))
(declare-function nl-ffi-memory-address "nl-ffi-memory" (owner))
(declare-function nl-ffi-memory-release "nl-ffi-memory" (owner))
(declare-function ptr-write-u32 "ext:nelisp-runtime" (address offset value))
(declare-function ptr-write-bytes "ext:nelisp-runtime" (address string))

(defvar image-scaling-factor)

(defvar emacs-cc-image-1--canvases (make-hash-table :test 'eq :weakness 'key)
  "Canvas entries by image specification, compared with `eq'.
An entry is a vector [WIDTH HEIGHT OWNER ADDRESS SURFACE].")

(defvar emacs-cc-image-1--canvas-entries nil
  "Every live canvas entry, to free those whose specification died.")

(defvar emacs-cc-image-1-canvas-release-function nil
  "Function of a canvas entry, called before its pixel memory is freed.")

(defvar emacs-cc-image-1-canvas-changed-function nil
  "Function of an image specification, called after `canvas-refresh'.")

(defun emacs-cc-image-1--margin-p (value)
  (or (natnump value)
      (and (consp value) (natnump (car value)) (natnump (cdr value)))))

(defun emacs-cc-image-1--canvas-parse (spec)
  "Return the plist of canvas image SPEC, or nil when SPEC is not valid."
  (when (and (consp spec) (eq (car spec) 'image))
    (let ((tail (cdr spec)) (seen nil) (valid t))
      (while (and tail valid)
        (let ((key (car tail)))
          (if (not (and (symbolp key) (consp (cdr tail))))
              (setq valid nil)
            (let ((value (cadr tail)))
              (when (memq key '(:type :id :file :data :data-width :data-height
                                      :ascent :margin :relief))
                (setq valid
                      (and (not (memq key seen))
                           (cond ((eq key :type) (eq value 'canvas))
                                 ((eq key :id) (symbolp value))
                                 ((eq key :file) (stringp value))
                                 ((memq key '(:data-width :data-height))
                                  (and (integerp value) (> value 0)))
                                 ((eq key :ascent)
                                  (or (eq value 'center)
                                      (and (natnump value) (<= value 100))))
                                 ((eq key :margin)
                                  (emacs-cc-image-1--margin-p value))
                                 ((eq key :relief) (integerp value))
                                 (t t))))
                (push key seen)))
            (setq tail (cddr tail)))))
      (and valid
           (memq :type seen) (memq :id seen)
           (memq :data-width seen) (memq :data-height seen)
           (not (and (memq :file seen) (memq :data seen)))
           (<= (plist-get (cdr spec) :data-width)
               (/ 2147483647 4 (plist-get (cdr spec) :data-height)))
           (cdr spec)))))

(defun emacs-cc-image-1-display-image (display)
  "Return the canvas image in the `display' property value DISPLAY, or nil."
  (cond
   ((not (consp display)) nil)
   ((eq (car display) 'image)
    (and (eq (plist-get (cdr display) :type) 'canvas)
         (emacs-cc-image-1--canvas-parse display)
         display))
   ((consp (car display))
    (let (found)
      (while (and (consp display) (not found))
        (let ((spec (car display)))
          (when (eq (car-safe spec) 'image)
            (setq found (emacs-cc-image-1-display-image spec))))
        (setq display (cdr display)))
      found))))

(defun emacs-cc-image-1-image-metrics (spec font-ascent font-descent cell-width)
  "Return the pixel geometry of canvas image SPEC, or nil.
The value is (WIDTH HEIGHT ASCENT HMARGIN VMARGIN IMAGE-WIDTH IMAGE-HEIGHT),
where WIDTH and HEIGHT include the margins.  FONT-ASCENT and FONT-DESCENT
place a centered image; CELL-WIDTH drives the automatic scaling factor."
  (let ((plist (emacs-cc-image-1--canvas-parse spec)))
    (when plist
      (let* ((scale (plist-get plist :scale))
             (factor
              (cond ((numberp scale) scale)
                    ((eq scale 'default)
                     (let ((set (and (boundp 'image-scaling-factor)
                                     image-scaling-factor)))
                       (cond ((numberp set) set)
                             ((and (numberp cell-width) (> cell-width 10))
                              (/ cell-width 10.0))
                             (t 1))))
                    (t 1)))
             (factor (if (> factor 0) factor 1))
             (width (max 1 (round (* factor (plist-get plist :data-width)))))
             (height (max 1 (round (* factor (plist-get plist :data-height)))))
             (margin (or (plist-get plist :margin) 0))
             (hm (if (consp margin) (car margin) margin))
             (vm (if (consp margin) (cdr margin) margin))
             (ascent (or (plist-get plist :ascent) 50)))
        (list (+ width hm hm) (+ height vm vm)
              (if (eq ascent 'center)
                  (/ (+ height vm font-ascent (- font-descent) 1) 2)
                (/ (* (+ height vm) ascent) 100))
              hm vm width height)))))

(defun emacs-cc-image-1--canvas-release (entry)
  "Free the pixel memory of canvas ENTRY."
  (when (aref entry 2)
    (when emacs-cc-image-1-canvas-release-function
      (funcall emacs-cc-image-1-canvas-release-function entry))
    (nl-ffi-memory-release (aref entry 2))
    (aset entry 2 nil)
    (aset entry 3 0)))

(defun emacs-cc-image-1--canvas-sweep ()
  "Free the pixel memory of canvases whose specification was collected."
  (let ((live (make-hash-table :test 'eq)) (kept nil))
    (maphash (lambda (_spec entry) (puthash entry t live))
             emacs-cc-image-1--canvases)
    (dolist (entry emacs-cc-image-1--canvas-entries)
      (if (gethash entry live)
          (push entry kept)
        (emacs-cc-image-1--canvas-release entry)))
    (setq emacs-cc-image-1--canvas-entries kept)))

(defun emacs-cc-image-1-canvas-release-all ()
  "Free every canvas buffer; the next display loads the data again."
  (dolist (entry emacs-cc-image-1--canvas-entries)
    (emacs-cc-image-1--canvas-release entry))
  (setq emacs-cc-image-1--canvas-entries nil)
  (clrhash emacs-cc-image-1--canvases))

(defun emacs-cc-image-1--file-bytes (file)
  "Return the bytes of FILE as a unibyte string."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert-file-contents-literally (expand-file-name file))
    (buffer-string)))

(defun emacs-cc-image-1--canvas-load (entry plist)
  "Copy the :data or :file of PLIST into the pixel buffer of ENTRY.
As GNU does, report bad data with a message and do not signal."
  (let* ((count (* (aref entry 0) (aref entry 1)))
         (address (aref entry 3))
         (data (plist-get plist :data))
         (file (plist-get plist :file)))
    (cond
     ((stringp data)
      (cond ((multibyte-string-p data)
             (message "Canvas :data string must be unibyte"))
            ((/= (string-bytes data) (* 4 count))
             (message "Canvas :data size mismatch"))
            (t (ptr-write-bytes address data))))
     ((vectorp data)
      (if (/= (length data) count)
          (message "Canvas :data size mismatch")
        (let ((i 0) (offset 0) pixel)
          (while (< i count)
            (setq pixel (aref data i))
            (if (and (integerp pixel) (>= pixel 0) (< pixel 4294967296))
                (progn (ptr-write-u32 address offset pixel)
                       (setq i (1+ i) offset (+ offset 4)))
              (message "Expected 0 <= datum < 2**32 in the canvas :data vector")
              (setq i count))))))
     (file
      (condition-case nil
          (let ((bytes (emacs-cc-image-1--file-bytes file)))
            (if (/= (string-bytes bytes) (* 4 count))
                (message "Canvas :file size mismatch for %s" file)
              (ptr-write-bytes address bytes)))
        (file-error (message "Cannot open image :file for canvas %s" file)))))))

(defun emacs-cc-image-1-canvas-entry (spec)
  "Return the canvas entry of image SPEC, creating or resizing it, or nil."
  (let ((plist (emacs-cc-image-1--canvas-parse spec)))
    (when plist
      (let ((entry (gethash spec emacs-cc-image-1--canvases))
            (width (plist-get plist :data-width))
            (height (plist-get plist :data-height)))
        (unless (and entry (aref entry 2)
                     (= (aref entry 0) width) (= (aref entry 1) height))
          (if entry
              (emacs-cc-image-1--canvas-release entry)
            (emacs-cc-image-1--canvas-sweep)
            (setq entry (vector 0 0 nil 0 nil))
            (push entry emacs-cc-image-1--canvas-entries)
            (puthash spec entry emacs-cc-image-1--canvases))
          (require 'nl-ffi-memory)
          (let ((owner (nl-ffi-memory-allocate (* 4 width height))))
            (aset entry 0 width)
            (aset entry 1 height)
            (aset entry 2 owner)
            (aset entry 3 (nl-ffi-memory-address owner)))
          (emacs-cc-image-1--canvas-load entry plist))
        entry))))

(defun emacs-cc-image-1--graphic-p (&optional frame)
  "Return non-nil when FRAME (nil or t for the selected one) is graphic."
  (let ((frame (and (not (eq frame t)) frame)))
    ;; `display-graphic-p' does not know the XCB frame; its frontend does.
    (and (or (and (fboundp 'nelisp-gui-pango--gui-frame-p)
                  (nelisp-gui-pango--gui-frame-p frame))
             ;; In timers `selected-frame' can be nil; ask the XCB frame.
             (and (not frame)
                  (fboundp 'nelisp-gui-pango--current-frame)
                  (fboundp 'emacs-frame-backend)
                  (ignore-errors
                    (eq (emacs-frame-backend (nelisp-gui-pango--current-frame))
                        'xcb)))
             (and (fboundp 'display-graphic-p) (display-graphic-p frame)))
         t)))

(unless (fboundp 'canvas-refresh)
  (defun canvas-refresh (image &optional reload-data)
    "Refresh canvas IMAGE and update it on screen.
If RELOAD-DATA is non-nil, reload the :data or :file from the image
specification before redrawing the canvas."
    (let ((entry (emacs-cc-image-1-canvas-entry image)))
      (unless entry
        (signal 'error '("Not a canvas")))
      (when reload-data
        (emacs-cc-image-1--canvas-load entry (cdr image)))
      (when emacs-cc-image-1-canvas-changed-function
        (funcall emacs-cc-image-1-canvas-changed-function image))
      nil)))
(unless (fboundp 'clear-image-cache)
  (defun clear-image-cache (&optional filter animation-filter)
    "Clear the image and animation caches.
FILTER nil or a frame means clear all images in the selected frame.
FILTER t means clear the image caches of all frames.
Anything else means clear only those images that refer to FILTER,
which is then usually a filename.

This function also clears the image animation cache.
ANIMATION-FILTER nil means clear all animation cache entries.
Otherwise, clear the image spec eq to ANIMATION-FILTER only
from the animation cache, and do not clear any image caches.
This can help reduce memory usage after an animation is stopped
but the image is still displayed."
    (when animation-filter
      (unless (consp animation-filter)
        (signal 'wrong-type-argument (list 'consp animation-filter))))
    (if (emacs-cc-image-1--graphic-p (and (framep filter) filter))
        (emacs-cc-image-1--canvas-sweep)
      (when (or (null filter) (eq filter t))
        (emacs-cc-image-1--display-error)))
    nil))
(unless (fboundp 'image-cache-size)
  (defun image-cache-size () "Return the size of the image cache." 0))
(unless (fboundp 'image-flush)
  (defun image-flush (spec &optional frame)
    "Flush the image with specification SPEC on frame FRAME.
This removes the image from the Emacs image cache.  If SPEC specifies
an image file, the next redisplay of this image will read from the
current contents of that file.

FRAME nil or omitted means use the selected frame.
FRAME t means refresh the image on all frames."
    (unless (emacs-cc-image-1--valid-spec-p spec)
      (signal 'error '("Invalid image specification")))
    ;; A canvas keeps its pixels when flushed, as in GNU; there is no
    ;; other image cache here.
    (if (emacs-cc-image-1--graphic-p frame)
        (emacs-cc-image-1--canvas-sweep)
      (emacs-cc-image-1--display-error))
    nil))
(unless (fboundp 'image-mask-p)
  (defun image-mask-p (spec &optional frame)
    "Return t if image SPEC has a mask bitmap.
FRAME is the frame on which the image will be displayed.  FRAME nil
or omitted means use the selected frame."
    (ignore frame)
    (if (not (emacs-cc-image-1--valid-spec-p spec))
        (signal 'error '("Invalid image specification"))
      (emacs-cc-image-1--display-error))))
(unless (fboundp 'image-metadata)
  (defun image-metadata (spec &optional frame)
    "Return metadata for image SPEC.
FRAME is the frame on which the image will be displayed.  FRAME nil
or omitted means use the selected frame."
    (ignore frame)
    (when (emacs-cc-image-1--valid-spec-p spec)
      (emacs-cc-image-1--display-error))
    nil))
(unless (fboundp 'imagep)
  (defun imagep (spec)
    "Value is non-nil if SPEC is a valid image specification."
    (and (emacs-cc-image-1--valid-spec-p spec) t)))
(unless (fboundp 'image-size)
  (defun image-size (spec &optional pixels frame)
    "Return the size of image SPEC as pair (WIDTH . HEIGHT).
PIXELS non-nil means return the size in pixels, otherwise return the
size in canonical character units.

FRAME is the frame on which the image will be displayed.  FRAME nil
or omitted means use the selected frame.

Calling this function will result in the image being stored in the image
cache.  If this is not desirable, call image-flush after calling this function."
    (unless (emacs-cc-image-1--valid-spec-p spec)
      (signal 'error '("Invalid image specification")))
    (unless (and (eq (plist-get (cdr spec) :type) 'canvas)
                 (emacs-cc-image-1--graphic-p frame))
      (emacs-cc-image-1--display-error))
    (let* ((cell-width (frame-char-width))
           (cell-height (frame-char-height))
           (ascent (or (bound-and-true-p nelisp-gui-pango-baseline)
                       cell-height))
           (metrics (emacs-cc-image-1-image-metrics
                     spec ascent (- cell-height ascent) cell-width)))
      (if pixels
          (cons (nth 0 metrics) (nth 1 metrics))
        (cons (/ (float (nth 0 metrics)) cell-width)
              (/ (float (nth 1 metrics)) cell-height))))))
(unless (fboundp 'image-transforms-p)
  (defun image-transforms-p (&optional frame)
    "Test whether FRAME supports image transformation.
Return list of capabilities if FRAME supports native transforms, nil otherwise.
FRAME defaults to the selected frame."
    (when (and frame (not (eq frame t)) (not (frame-live-p frame)))
      (signal 'wrong-type-argument (list 'frame-live-p frame)))
    nil))
(unless (fboundp 'init-image-library)
  (defun init-image-library (type)
    "Initialize image library implementing image type TYPE.
Return t if TYPE is a supported image type.

If image libraries are loaded dynamically (currently the case only on
MS-Windows), load the library for TYPE if it is not yet loaded, using
the library file(s) specified by dynamic-library-alist."
    ;; No ImageMagick or Ghostscript backend exists here.  Claiming them
    ;; made treemacs choose `imagemagick' icons and fail in `create-image';
    ;; GNU built without those libraries answers nil as well.
    (and (or (memq type '(png jpeg gif tiff xpm svg pbm))
             (and (eq type 'canvas) (emacs-cc-image-1--graphic-p)))
         t)))
;; The vendored image.el predates canvas images; GNU Emacs 32's
;; `create-image' gives each of them the mandatory :id.
(defun emacs-cc-image-1--add-canvas-id (image)
  "Return IMAGE, adding a unique :id to a canvas image without one."
  (if (and (eq (plist-get (cdr image) :type) 'canvas)
           (not (plist-get (cdr image) :id)))
      (append image (list :id (gensym)))
    image))
(with-eval-after-load 'image
  (advice-add 'create-image :filter-return #'emacs-cc-image-1--add-canvas-id))

(unless (fboundp 'image-type-available-p)
  (defun image-type-available-p (type)
    "Return t if image type TYPE is available."
    (init-image-library type)))
(defvar image-types '(png jpeg gif tiff xpm svg pbm canvas)
  "List of potentially supported image types.
Each element of the list is a symbol for an image type, like `jpeg' or `png'.
To check whether it is really supported, use `image-type-available-p'.
GNU defines this in image.c; `image--check-type' (image.el) rejects any type
that is not a member, so an unbound or nil value makes `create-image' fail.")
(provide 'emacs-cc-image-1)
