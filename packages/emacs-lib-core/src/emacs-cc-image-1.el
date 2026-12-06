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
         (and valid (memq type '(png jpeg gif tiff xpm xbm svg pbm
                                      imagemagick postscript))))))
(defun emacs-cc-image-1--display-error ()
  (signal 'error '("Window system frame should be used")))
(defconst emacs-cc-image-1--cache-entry-limit 128)
(defconst emacs-cc-image-1--cache-byte-limit (* 32 1024 1024))
(defvar emacs-cc-image-1--cache nil)
(defvar emacs-cc-image-1--cache-order nil
  "Cache keys in insertion order, most recent first.")
(defvar emacs-cc-image-1--cache-bytes 0)

(defun emacs-cc-image-1--frame-key (frame)
  (let ((actual (or frame (selected-frame))))
    (if (emacs-frame-p actual) (emacs-frame-id actual) actual)))

(defun emacs-cc-image-1--cache-key (spec frame kind)
  (let* ((frame (or frame (selected-frame)))
         (properties (cdr spec))
         (file (plist-get properties :file)))
    (list (emacs-cc-image-1--frame-key frame)
          (frame-parameter frame 'foreground-color)
          (frame-parameter frame 'background-color)
          (emacs-cc-image-1--scale properties frame)
          (when (stringp file) (expand-file-name (emacs-cc-image-1--file file)))
          spec kind)))

(defun emacs-cc-image-1--cache-get (key)
  (when emacs-cc-image-1--cache
    (car (gethash key emacs-cc-image-1--cache))))

(defun emacs-cc-image-1--cache-remove (key)
  (let ((entry (gethash key emacs-cc-image-1--cache)))
    (when entry
      (setq emacs-cc-image-1--cache-bytes (- emacs-cc-image-1--cache-bytes (cdr entry))
            emacs-cc-image-1--cache-order (delete key emacs-cc-image-1--cache-order))
      (remhash key emacs-cc-image-1--cache))))

(defun emacs-cc-image-1--cache-put (key value payload-bytes)
  (let* ((data (plist-get (cdr (nth 5 key)) :data))
         (bytes (+ 128 payload-bytes (if (stringp data) (string-bytes data) 0))))
    (when (<= bytes emacs-cc-image-1--cache-byte-limit)
      (unless emacs-cc-image-1--cache
        (setq emacs-cc-image-1--cache (make-hash-table :test 'equal)))
      (emacs-cc-image-1--cache-remove key)
      (while (or (>= (hash-table-count emacs-cc-image-1--cache)
                     emacs-cc-image-1--cache-entry-limit)
                 (> (+ emacs-cc-image-1--cache-bytes bytes)
                    emacs-cc-image-1--cache-byte-limit))
        (emacs-cc-image-1--cache-remove (car (last emacs-cc-image-1--cache-order))))
      (let ((saved-key (copy-tree key)))
        (when (stringp data)
          (plist-put (cdr (nth 5 saved-key)) :data (copy-sequence data)))
        (puthash saved-key (cons value bytes) emacs-cc-image-1--cache)
        (push saved-key emacs-cc-image-1--cache-order)
        (setq emacs-cc-image-1--cache-bytes (+ emacs-cc-image-1--cache-bytes bytes)))))
  value)

(defun emacs-cc-image-1--animation-spec (spec)
  (let ((tail (cdr-safe spec))
        (result nil))
    (while (consp (cdr-safe tail))
      (unless (eq (car tail) :index)
        (push (car tail) result)
        (push (cadr tail) result))
      (setq tail (cddr tail)))
    (cons (car-safe spec) (nreverse result))))

(unless (fboundp 'clear-image-cache)
  (defun clear-image-cache (&optional filter animation-filter)
    "Clear image cache entries for FILTER.
With a frame or nil, clear that frame or the selected frame.
With t, clear all frames.  A filename clears matching file-backed images.
ANIMATION-FILTER, when supplied, clears only matching animation entries."
    (when animation-filter
      (unless (consp animation-filter)
        (signal 'wrong-type-argument (list 'consp animation-filter))))
    (let ((frame-key (when (or (null filter) (framep filter))
                       (emacs-cc-image-1--frame-key filter)))
          (filename (when (stringp filter) (expand-file-name filter)))
          (animation (when animation-filter
                       (emacs-cc-image-1--animation-spec animation-filter))))
      (dolist (key emacs-cc-image-1--cache-order)
        (when (cond
               (animation-filter
                (and (eq (nth 6 key) 'animation)
                     (equal animation (emacs-cc-image-1--animation-spec (nth 5 key)))))
               ((eq filter t) t)
               (frame-key (equal frame-key (car key)))
               (filename (or (equal filename (nth 4 key))
                             (equal filter (plist-get (cdr (nth 5 key)) :file))))
               ((eq filter 'auto) (eq (plist-get (cdr (nth 5 key)) :scale) 'default)))
          (emacs-cc-image-1--cache-remove key))))
    nil))

(unless (fboundp 'image-cache-size)
  (defun image-cache-size ()
    "Return the estimated retained bytes in all frame image caches."
    emacs-cc-image-1--cache-bytes))

(unless (fboundp 'image-flush)
  (defun image-flush (spec &optional frame)
    "Evict all cached values for image SPEC on FRAME.
FRAME nil means the selected frame, and t means all frames."
    (unless (emacs-cc-image-1--valid-spec-p spec)
      (signal 'error '("Invalid image specification")))
    (let ((frame-key (unless (eq frame t) (emacs-cc-image-1--frame-key frame))))
      (dolist (key emacs-cc-image-1--cache-order)
        (when (and (or (eq frame t) (equal frame-key (car key)))
                   (equal spec (nth 5 key)))
          (emacs-cc-image-1--cache-remove key))))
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
    "Return metadata for image SPEC on FRAME when the decoder provides it."
    (when (eq (plist-get (cdr-safe spec) :type) 'gif)
      (cdr (emacs-cc-image-1--decoded spec frame)))))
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

(defun emacs-cc-image-1--intrinsic-size (spec data)
  (let* ((properties (cdr spec))
         (type (plist-get properties :type))
         (width (plist-get properties :width))
         (height (plist-get properties :height)))
    (if (and (eq type 'xbm) (integerp width) (> width 0)
             (integerp height) (> height 0))
        (cons width height)
      (emacs-cc-image-1--header-size type data))))

(defun emacs-cc-image-1--header (spec)
  (let* ((properties (cdr spec))
         (type (plist-get properties :type))
         (data (plist-get properties :data))
         (file (plist-get properties :file)))
    (cond
     ((stringp data) (emacs-cc-image-1--intrinsic-size spec data))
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
      (let* ((key (emacs-cc-image-1--cache-key spec frame 'header))
             (header (or (emacs-cc-image-1--cache-get key)
                         (let ((size (emacs-cc-image-1--header spec)))
                           (when size (emacs-cc-image-1--cache-put key size 0))))))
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
(defconst emacs-cc-image-1--lisp-decoders
  '((xpm . emacs-cc-image-1--decode-xpm)
    (xbm . emacs-cc-image-1--decode-xbm)
    (pbm . emacs-cc-image-1--decode-pbm)))

(defun emacs-cc-image-1--invalid-data ()
  (error "Invalid image data"))

(defun emacs-cc-image-1--surface (width height)
  (let ((stride (* width 4)))
    (unless (and (> width 0) (> height 0)
                 (<= (* stride height) emacs-cc-image-1--cache-byte-limit))
      (error "Image dimensions exceed the surface limit"))
    (vector width height stride 'cairo-argb32
            (string-as-unibyte (make-string (* stride height) 0)))))

(defun emacs-cc-image-1--rgb-pixel (red green blue)
  (unibyte-string blue green red 255))

(defun emacs-cc-image-1--color (name fallback frame)
  (let ((rgb (and (stringp name)
                  (or (ignore-errors (emacs-cc-xfaces-1--color name))
                      (and (fboundp 'color-values)
                           (ignore-errors (color-values name frame)))))))
    (if rgb (emacs-cc-image-1--rgb-pixel (ash (car rgb) -8)
                                        (ash (cadr rgb) -8)
                                        (ash (caddr rgb) -8))
      fallback)))

(defun emacs-cc-image-1--bitmap-colors (spec frame)
  (let* ((p (cdr spec))
         (black (emacs-cc-image-1--rgb-pixel 0 0 0))
         (white (emacs-cc-image-1--rgb-pixel 255 255 255))
         (fg (emacs-cc-image-1--color (frame-parameter frame 'foreground-color) black frame))
         (bg (emacs-cc-image-1--color (frame-parameter frame 'background-color) white frame)))
    (cons (emacs-cc-image-1--color (plist-get p :foreground) fg frame)
          (emacs-cc-image-1--color (plist-get p :background) bg frame))))

(defun emacs-cc-image-1--put-pixel (buffer offset pixel)
  (aset buffer offset (aref pixel 0))
  (aset buffer (+ offset 1) (aref pixel 1))
  (aset buffer (+ offset 2) (aref pixel 2))
  (aset buffer (+ offset 3) (aref pixel 3)))

(defun emacs-cc-image-1--decode-xbm (data size spec frame)
  (let* ((width (car size))
         (height (cdr size))
         (surface (emacs-cc-image-1--surface width height))
         (pixels (aref surface 4))
         (colors (emacs-cc-image-1--bitmap-colors spec frame))
         (raw (and (plist-get (cdr spec) :width) (plist-get (cdr spec) :height)))
         (word-size (if (and (not raw) (string-match "\\_<short\\_>" data)) 16 8))
         (offset (if raw 0 (and (string-match "{" data) (match-end 0))))
         (output 0)
         word)
    (unless offset (emacs-cc-image-1--invalid-data))
    (dotimes (_ height)
      (dotimes (x width)
        (when (zerop (% x word-size))
          (if raw
              (progn
                (when (>= offset (length data)) (emacs-cc-image-1--invalid-data))
                (setq word (aref data offset) offset (1+ offset)))
            (unless (and (string-match "[ \t\r\n,]*\\(0[xX][[:xdigit:]]+\\|[0-9]+\\)" data offset)
                         (= offset (match-beginning 0)))
              (emacs-cc-image-1--invalid-data))
            (let ((token (match-string 1 data)))
              (setq offset (match-end 0)
                    word (cond
                          ((string-match-p "^0[xX]" token)
                           (string-to-number (substring token 2) 16))
                          ((string-prefix-p "0" token) (string-to-number token 8))
                          (t (string-to-number token)))))))
        (emacs-cc-image-1--put-pixel pixels output
                                     (if (zerop (logand word 1)) (cdr colors) (car colors)))
        (setq word (ash word -1) output (+ output 4))))
    surface))

(defun emacs-cc-image-1--pnm-number (data offset &optional one-bit)
  (unless (and (string-match
                (concat "\\(?:[ \t\r\n\f]\\|#[^\r\n]*[\r\n]\\)*\\("
                        (if one-bit "[01]" "[0-9]+") "\\)")
                data offset)
               (= offset (match-beginning 0)))
    (emacs-cc-image-1--invalid-data))
  (string-to-number (match-string 1 data)))

(defun emacs-cc-image-1--decode-pbm (data size spec frame)
  (let* ((kind (- (aref data 1) ?0))
         (raw (> kind 3))
         (mono (memq kind '(1 4)))
         (rgb (memq kind '(3 6)))
         (width (car size))
         (height (cdr size))
         (surface (emacs-cc-image-1--surface width height))
         (pixels (aref surface 4))
         (colors (and mono (emacs-cc-image-1--bitmap-colors spec frame)))
         (offset (progn
                   (emacs-cc-image-1--pnm-number data 2)
                   (emacs-cc-image-1--pnm-number data (match-end 0))
                   (match-end 0)))
         (maximum 1)
         (output 0)
         (length (length data)))
    (unless mono
      (setq maximum (emacs-cc-image-1--pnm-number data offset)
            offset (match-end 0))
      (unless (<= 1 maximum 65535) (emacs-cc-image-1--invalid-data)))
    (when raw
      (unless (and (< offset length) (memq (aref data offset) '(32 9 10 13 12)))
        (emacs-cc-image-1--invalid-data))
      (setq offset (1+ offset)))
    (let ((bytes (if (> maximum 255) 2 1)))
      (dotimes (_ height)
        (let ((bits 0))
          (dotimes (x width)
            (cond
             (mono
              (if raw
                  (when (zerop (% x 8))
                    (when (>= offset length) (emacs-cc-image-1--invalid-data))
                    (setq bits (aref data offset) offset (1+ offset)))
                (setq bits (ash (emacs-cc-image-1--pnm-number data offset t) 7)
                      offset (match-end 0)))
              (emacs-cc-image-1--put-pixel
               pixels output (if (zerop (logand bits 128)) (cdr colors) (car colors)))
              (setq bits (ash bits 1)))
             (t
              (dotimes (channel (if rgb 3 1))
                (let ((value
                       (if raw
                           (prog1
                               (if (<= (+ offset bytes) length)
                                   (emacs-cc-image-1--uint data offset bytes)
                                 (emacs-cc-image-1--invalid-data))
                             (setq offset (+ offset bytes)))
                         (prog1 (emacs-cc-image-1--pnm-number data offset)
                           (setq offset (match-end 0))))))
                  (when (> value maximum) (emacs-cc-image-1--invalid-data))
                  (setq value (ash (/ (* value 65535) maximum) -8))
                  (if rgb (aset pixels (+ output (- 2 channel)) value)
                    (aset pixels output value)
                    (aset pixels (+ output 1) value)
                    (aset pixels (+ output 2) value))))
              (aset pixels (+ output 3) 255)))
            (setq output (+ output 4))))))
    surface))

(defun emacs-cc-image-1--xpm-string (data offset)
  (unless (string-match
           "\\(?:/\\*\\(?:[^*]\\|\\*[^/]\\)*\\*/\\)\\|\\(\"\\(?:[^\"\\\\]\\|\\\\.\\)*\"\\)"
           data offset)
    (emacs-cc-image-1--invalid-data))
  (while (not (match-beginning 1))
    (unless (string-match
             "\\(?:/\\*\\(?:[^*]\\|\\*[^/]\\)*\\*/\\)\\|\\(\"\\(?:[^\"\\\\]\\|\\\\.\\)*\"\\)"
             data (match-end 0))
      (emacs-cc-image-1--invalid-data)))
  (cons (car (read-from-string (match-string 1 data))) (match-end 0)))

(defun emacs-cc-image-1--xpm-color (line cpp spec frame)
  (let ((offset cpp)
        color symbolic gray mono)
    (while (string-match "[ \t]+\\(c\\|s\\|g4?\\|m\\)[ \t]+\\([^ \t]+\\(?:[ \t]+[^ \t]+\\)*\\)"
                         line offset)
      (let* ((key (match-string 1 line))
             (value (match-string 2 line))
             (start (match-beginning 2))
             (next (if (string-match "[ \t]+\\(?:c\\|s\\|g4?\\|m\\)[ \t]+" value)
                       (+ start (match-beginning 0))
                     (length line))))
        (setq value (substring line start next) offset next)
        (pcase key
          ("c" (setq color value))
          ("s" (setq symbolic value))
          ((or "g" "g4") (setq gray value))
          ("m" (setq mono value)))))
    (setq color (or (cdr (assoc symbolic (plist-get (cdr spec) :color-symbols)))
                    color gray mono))
    (if (and color (string-equal (downcase color) "none"))
        (unibyte-string 0 0 0 0)
      (emacs-cc-image-1--color color (car (emacs-cc-image-1--bitmap-colors spec frame)) frame))))

(defun emacs-cc-image-1--decode-xpm (data size spec frame)
  (let* ((width (car size))
         (height (cdr size))
         (surface (emacs-cc-image-1--surface width height))
         (pixels (aref surface 4))
         (start (string-match "{" data))
         (header (and start (emacs-cc-image-1--xpm-string data (1+ start))))
         (fields (and header (split-string (car header))))
         (colors (string-to-number (or (nth 2 fields) "")))
         (cpp (string-to-number (or (nth 3 fields) "")))
         (offset (cdr header))
         (palette (make-hash-table :test 'equal))
         (output 0))
    (unless (and (> colors 0) (> cpp 0)) (emacs-cc-image-1--invalid-data))
    (dotimes (_ colors)
      (let* ((entry (emacs-cc-image-1--xpm-string data offset))
             (line (car entry)))
        (setq offset (cdr entry))
        (unless (>= (length line) cpp) (emacs-cc-image-1--invalid-data))
        (puthash (substring line 0 cpp)
                 (emacs-cc-image-1--xpm-color line cpp spec frame) palette)))
    (dotimes (_ height)
      (let* ((entry (emacs-cc-image-1--xpm-string data offset))
             (row (car entry)))
        (setq offset (cdr entry))
        (unless (= (length row) (* width cpp)) (emacs-cc-image-1--invalid-data))
        (dotimes (x width)
          (let ((pixel (gethash (substring row (* x cpp) (* (1+ x) cpp)) palette)))
            (unless pixel (emacs-cc-image-1--invalid-data))
            (emacs-cc-image-1--put-pixel pixels output pixel)
            (setq output (+ output 4))))))
    surface))

(defun emacs-cc-image-1--image-data (spec)
  (let ((data (plist-get (cdr spec) :data))
        (file (plist-get (cdr spec) :file)))
    (cond
     ((stringp data) (string-as-unibyte data))
     ((stringp file)
      (with-temp-buffer
        (set-buffer-multibyte nil)
        (insert-file-contents-literally (emacs-cc-image-1--file file))
        (buffer-string)))
     (t (emacs-cc-image-1--invalid-data)))))

(defconst emacs-cc-image-1--ffi-decoders
  '((png . emacs-cc-image-2--decode-png)
    (jpeg . emacs-cc-image-2--decode-jpeg)
    (gif . emacs-cc-image-2--decode-gif)
    (svg . emacs-cc-image-2--decode-svg)))

(defun emacs-cc-image-1--ffi-decoder (type)
  (let ((entry (assq type emacs-cc-image-1--ffi-decoders)))
    (when (and entry (require 'emacs-cc-image-2 nil t)
               (emacs-cc-image-2--available-p type))
      (cdr entry))))

(defun emacs-cc-image-1--decoded (spec frame)
  (when (emacs-cc-image-1--valid-spec-p spec)
    (let* ((type (plist-get (cdr spec) :type))
           (decoder (or (cdr (assq type emacs-cc-image-1--lisp-decoders))
                        (emacs-cc-image-1--ffi-decoder type))))
      (when decoder
        (condition-case nil
            (let* ((kind (if (eq type 'gif) 'animation 'pixels))
                   (key (emacs-cc-image-1--cache-key spec frame kind)))
              (or (emacs-cc-image-1--cache-get key)
                  (save-match-data
                    (let* ((data (emacs-cc-image-1--image-data spec))
                           (size (emacs-cc-image-1--intrinsic-size spec data))
                           (decoded (and size (funcall decoder data size spec frame)))
                           (result (if (vectorp decoded) (list decoded) decoded)))
                      (when result
                        (emacs-cc-image-1--cache-put
                         key result (length (aref (car result) 4))))))))
          (error nil))))))

(defun emacs-image-surface (spec &optional frame)
  "Return the decoded surface for visible image SPEC on FRAME, or nil.
The returned vector is [WIDTH HEIGHT STRIDE FORMAT PIXELS].  FORMAT is
cairo-argb32.  PIXELS is a unibyte buffer in Cairo native-endian,
premultiplied ARGB32 format.  Treat the vector and buffer as read-only.
Dimensions are intrinsic.  The painter applies display scaling using
the dimensions from image-size, taking the spec margins into account."
  (car (emacs-cc-image-1--decoded spec frame)))

(unless (fboundp 'init-image-library)
  (defun init-image-library (type)
    "Initialize image library implementing image type TYPE.
Return t if TYPE has a usable decoder."
    (and (or (assq type emacs-cc-image-1--lisp-decoders)
             (emacs-cc-image-1--ffi-decoder type)) t)))
(defvar image-types
  (append (mapcar #'car emacs-cc-image-1--lisp-decoders)
          (mapcar #'car emacs-cc-image-1--ffi-decoders))
  "List of potentially supported image types.
Each element of the list is a symbol for an image type, like `jpeg' or `png'.
To check whether it is really supported, use `image-type-available-p'.")
(provide 'emacs-cc-image-1)
