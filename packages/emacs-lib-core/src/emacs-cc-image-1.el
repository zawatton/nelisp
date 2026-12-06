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
         (and valid (memq type '(png jpeg gif tiff xpm svg pbm
                                      imagemagick postscript))))))
(defun emacs-cc-image-1--display-error ()
  (signal 'error '("Window system frame should be used")))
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
    (if (or (null filter) (eq filter t))
        (emacs-cc-image-1--display-error)
      nil)))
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
    (ignore frame)
    (unless (emacs-cc-image-1--valid-spec-p spec)
      (signal 'error '("Invalid image specification")))
    (emacs-cc-image-1--display-error)))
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
(defvar image-scaling-factor 'auto)
(defconst emacs-cc-image-1--header-types '(png gif jpeg svg xpm xbm pbm))

(defun emacs-cc-image-1--uint (data offset count &optional little-endian)
  (let ((value 0))
    (dotimes (i count value)
      (setq value (+ (ash value 8)
                     (aref data (+ offset (if little-endian (- count i 1) i))))))))

(defun emacs-cc-image-1--jpeg-size (data)
  (when (string-prefix-p (unibyte-string 255 216) data)
    (let ((offset 2)
          (limit (length data)))
      (catch 'size
        (while (and (< offset limit) (= (aref data offset) 255))
          (while (and (< offset limit) (= (aref data offset) 255))
            (setq offset (1+ offset)))
          (when (>= offset limit) (throw 'size nil))
          (let ((marker (aref data offset)))
            (setq offset (1+ offset))
            (unless (or (= marker 1) (<= 208 marker 215))
              (when (or (= marker 217) (= marker 218) (>= (1+ offset) limit))
                (throw 'size nil))
              (let ((length (emacs-cc-image-1--uint data offset 2)))
                (when (< length 2) (throw 'size nil))
                (when (and (memq marker '(192 193 194 195 197 198 199
                                           201 202 203 205 206 207))
                           (>= length 8) (<= (+ offset 8) limit))
                  (throw 'size
                         (cons (emacs-cc-image-1--uint data (+ offset 5) 2)
                               (emacs-cc-image-1--uint data (+ offset 3) 2))))
                (setq offset (+ offset length))))))))))

(defconst emacs-cc-image-1--svg-number
  "[+-]?\\(?:[0-9]+\\(?:\\.[0-9]*\\)?\\|\\.[0-9]+\\)\\(?:[eE][+-]?[0-9]+\\)?")

(defun emacs-cc-image-1--svg-length (value)
  (when (and value
             (string-match
              (concat "\\`[ \t\r\n]*\\(" emacs-cc-image-1--svg-number
                      "\\)\\(px\\|in\\|cm\\|mm\\|pt\\|pc\\)?[ \t\r\n]*\\'") value))
    (* (string-to-number (match-string 1 value))
       (or (cdr (assoc (match-string 2 value) '(("in" . 96.0) ("cm" . 37.79527559055118)
                                                ("mm" . 3.779527559055118)
                                                ("pt" . 1.3333333333333333) ("pc" . 16.0))))
           1))))

(defun emacs-cc-image-1--svg-size (data)
  (let ((case-fold-search nil)
        (start 0)
        width height viewbox)
    (while (and (string-match "[ \t\r\n]*\\(?:<\\?[^?]*\\?>\\|<!--\\(?:[^-]\\|-[^-]\\)*-->\\)"
                              data start)
                (= start (match-beginning 0)))
      (setq start (match-end 0)))
    (when (and (string-match "[ \t\r\n]*<svg\\(?:[ \t\r\n]+\\([^>]*\\)\\)?/?>" data start)
               (= start (match-beginning 0)))
      (let ((attributes (or (match-string 1 data) ""))
            (offset 0))
        (while (string-match
                "\\([[:alpha:]_][-[:alnum:]_:]*\\)[ \t\r\n]*=[ \t\r\n]*\\(['\"]\\)\\([^'\"]*\\)\\2"
                attributes offset)
          (let ((name (match-string 1 attributes))
                (value (match-string 3 attributes)))
            (setq offset (match-end 0))
            (pcase name
              ("width" (setq width (emacs-cc-image-1--svg-length value)))
              ("height" (setq height (emacs-cc-image-1--svg-length value)))
              ("viewBox"
               (let ((parts (split-string value "[, \t\r\n]+" t)))
                 (when (and (= (length parts) 4)
                            (cl-every (lambda (part)
                                        (string-match-p
                                         (concat "\\`" emacs-cc-image-1--svg-number "\\'") part))
                                      parts))
                   (setq viewbox (mapcar #'string-to-number (cddr parts))))))))))
      (cond
       ((and width height) (cons width height))
       ((and viewbox (> (car viewbox) 0) (> (cadr viewbox) 0))
        (let ((ratio (/ (float (car viewbox)) (cadr viewbox))))
          (cond (width (cons width (/ width ratio)))
                (height (cons (* height ratio) height))
                (t (cons (car viewbox) (cadr viewbox))))))))))

(defun emacs-cc-image-1--xbm-dimension (data label)
  (when (string-match (concat "^[ \t]*#[ \t]*define[ \t]+[[:alnum:]_]+_"
                              label "[ \t]+\\([0-9]+\\)\\_>") data)
    (string-to-number (match-string 1 data))))

(defun emacs-cc-image-1--text-size (type data)
  (let ((case-fold-search nil))
    (pcase type
      ('xbm
       (cons (emacs-cc-image-1--xbm-dimension data "width")
             (emacs-cc-image-1--xbm-dimension data "height")))
      ('xpm
       (when (and (string-match-p "\\`[ \t\r\n]*/\\* XPM \\*/" data)
                  (string-match "\"[ \t]*\\([0-9]+\\)[ \t]+\\([0-9]+\\)[ \t]+[0-9]+[ \t]+[0-9]+\\(?:[ \t]\\|\"\\)" data))
         (cons (string-to-number (match-string 1 data))
               (string-to-number (match-string 2 data)))))
      ('pbm
       (let ((separator "\\(?:[ \t\r\n\f]\\|#[^\r\n]*[\r\n]\\)+"))
         (when (string-match
                (concat "\\`P[1-6]" separator "\\([0-9]+\\)" separator
                        "\\([0-9]+\\)[ \t\r\n\f#]") data)
           (cons (string-to-number (match-string 1 data))
                 (string-to-number (match-string 2 data))))))
      ('svg (emacs-cc-image-1--svg-size data)))))

(defun emacs-cc-image-1--header-size (type data)
  (save-match-data
    (let ((size
           (pcase type
             ('png
              (when (and (>= (length data) 33)
                         (string-prefix-p (unibyte-string 137 80 78 71 13 10 26 10
                                                          0 0 0 13 73 72 68 82) data))
                (cons (emacs-cc-image-1--uint data 16 4)
                      (emacs-cc-image-1--uint data 20 4))))
             ('gif
              (when (and (>= (length data) 13)
                         (or (string-prefix-p "GIF87a" data)
                             (string-prefix-p "GIF89a" data)))
                (cons (emacs-cc-image-1--uint data 6 2 t)
                      (emacs-cc-image-1--uint data 8 2 t))))
             ('jpeg (emacs-cc-image-1--jpeg-size data))
             (_ (emacs-cc-image-1--text-size type data)))))
      (when (and (numberp (car size)) (numberp (cdr size))
                 (< 0 (car size) 2147483648) (< 0 (cdr size) 2147483648))
        size))))

(defun emacs-cc-image-1--file (file)
  (if (and (not (file-name-absolute-p file)) (fboundp 'image-search-load-path))
      (or (image-search-load-path file) file)
    file))

(defun emacs-cc-image-1--header (spec)
  (let* ((properties (cdr spec))
         (type (plist-get properties :type))
         (data (plist-get properties :data))
         (file (plist-get properties :file)))
    (cond
     ((stringp data) (emacs-cc-image-1--header-size type data))
     ((stringp file)
      (let* ((path (emacs-cc-image-1--file file))
             (attributes (file-attributes path 'integer))
             (limit (min (if attributes (file-attribute-size attributes) 0) 1048576))
             (end (min limit 128))
             (start 0)
             size)
        (with-temp-buffer
          (set-buffer-multibyte nil)
          (while (and (< start end) (not size))
            (goto-char (point-max))
            (insert-file-contents-literally path nil start end)
            (setq size (emacs-cc-image-1--header-size type (buffer-string))
                  start end
                  end (min limit (* end 2))))
          size))))))

(defun emacs-cc-image-1--scale (properties frame)
  (let ((scale (plist-get properties :scale)))
    (if (eq scale 'default)
        (if (numberp image-scaling-factor)
            image-scaling-factor
          (max 1.0 (/ (frame-char-width frame) 10.0)))
      (if (and (numberp scale) (>= scale 0)) scale 1))))

(defun emacs-cc-image-1--scaled-dimension (size divisor scale)
  (min 2147483647 (ceiling (/ (* (float (truncate size)) scale) divisor))))

(defun emacs-cc-image-1--dimensions (size properties frame)
  (let* ((scale (emacs-cc-image-1--scale properties frame))
         (width (car size))
         (height (cdr size))
         (w (emacs-cc-image-1--scaled-dimension width 1 scale))
         (h (emacs-cc-image-1--scaled-dimension height 1 scale))
         (max-width (plist-get properties :max-width))
         (max-height (plist-get properties :max-height)))
    (when (and (natnump max-width) (< max-width w))
      (setq w max-width
            h (emacs-cc-image-1--scaled-dimension w width height)))
    (when (and (natnump max-height) (< max-height h))
      (setq h max-height
            w (emacs-cc-image-1--scaled-dimension h height width)))
    (cons w h)))

(unless (fboundp 'image-size)
  (defun image-size (spec &optional pixels frame)
    "Read the dimensions from the header of image SPEC.
Return pixel dimensions when PIXELS is non-nil, or dimensions in
canonical character units on FRAME (default the selected frame)."
    (let* ((properties (cdr-safe spec))
           (type (plist-get properties :type)))
      (unless (and (consp spec) (eq (car spec) 'image)
                   (memq type emacs-cc-image-1--header-types))
        (signal 'error '("Invalid image specification")))
      (let ((header (emacs-cc-image-1--header spec)))
        (unless header
          (error "Cannot determine %s image dimensions" type))
        (let* ((size (emacs-cc-image-1--dimensions header properties frame))
               (margin (plist-get properties :margin))
               (width (+ (car size) (* 2 (or (if (consp margin) (car margin) margin) 0))))
               (height (+ (cdr size) (* 2 (or (if (consp margin) (cdr margin) margin) 0)))))
          (if pixels (cons width height)
            (cons (/ (float width) (frame-char-width frame))
                  (/ (float height) (frame-char-height frame)))))))))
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
Return t if TYPE has a usable decoder."
    ;; Image-spec validation and redisplay's text fallback need no decoder.
    ;; Advertise formats here only when they can produce pixels.
    (ignore type)
    nil))
(defvar image-types nil
  "List of potentially supported image types.
Each element of the list is a symbol for an image type, like `jpeg' or `png'.
To check whether it is really supported, use `image-type-available-p'.")
(provide 'emacs-cc-image-1)
