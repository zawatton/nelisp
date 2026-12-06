;;; emacs-cc-image-2.el --- Optional external image decoders -*- lexical-binding: t; -*-

;; The generated reader extern table creates mandatory dependencies. These
;; externs resolve lazily against the owning DSO instead, through nl-ffi.
(defconst emacs-cc-image-2--externs
  '((png
     ("libpng16.so.16"
      ("png_image_begin_read_from_memory" :sint32 :pointer :pointer :uint64)
      ("png_image_finish_read" :sint32 :pointer :pointer :pointer :sint32 :pointer)
      ("png_image_free" :void :pointer)))
    (jpeg
     ;; GdkPixbuf's JPEG loader calls libjpeg and owns its longjmp recovery.
     ("libgdk_pixbuf-2.0.so.0"
      ("gdk_pixbuf_loader_new_with_type" :pointer :pointer :pointer)
      ("gdk_pixbuf_loader_write" :sint32 :pointer :pointer :uint64 :pointer)
      ("gdk_pixbuf_loader_close" :sint32 :pointer :pointer)
      ("gdk_pixbuf_loader_get_pixbuf" :pointer :pointer)
      ("gdk_pixbuf_get_pixels" :pointer :pointer)
      ("gdk_pixbuf_get_n_channels" :sint32 :pointer)
      ("gdk_pixbuf_get_width" :sint32 :pointer)
      ("gdk_pixbuf_get_height" :sint32 :pointer)
      ("gdk_pixbuf_get_rowstride" :sint32 :pointer))
     ("libjpeg.so.62" ("jpeg_std_error" :pointer :pointer))
     ("libgobject-2.0.so.0" ("g_object_unref" :void :pointer))
     ("libpixman-1.so.0"
      ("pixman_image_create_bits" :pointer :uint32 :sint32 :sint32 :pointer :sint32)
      ("pixman_image_composite32" :void :sint32 :pointer :pointer :pointer
       :sint32 :sint32 :sint32 :sint32 :sint32 :sint32 :sint32 :sint32)
      ("pixman_image_unref" :sint32 :pointer)))
    (gif
     ("libgif.so.7"
      ("DGifOpenFileName" :pointer :pointer :pointer)
      ("DGifSlurp" :sint32 :pointer)
      ("DGifSavedExtensionToGCB" :sint32 :pointer :sint32 :pointer)
      ("DGifCloseFile" :sint32 :pointer :pointer))
     ("libpixman-1.so.0"
      ("pixman_image_create_bits" :pointer :uint32 :sint32 :sint32 :pointer :sint32)
      ("pixman_image_set_indexed" :void :pointer :pointer)
      ("pixman_fill" :sint32 :pointer :sint32 :sint32 :sint32 :sint32 :sint32 :sint32 :uint32)
      ("pixman_image_composite32" :void :sint32 :pointer :pointer :pointer
       :sint32 :sint32 :sint32 :sint32 :sint32 :sint32 :sint32 :sint32)
      ("pixman_image_unref" :sint32 :pointer)))
    (svg
     ("librsvg-2.so.2"
      ("rsvg_handle_new_from_data" :pointer :pointer :uint64 :pointer)
      ("rsvg_handle_set_stylesheet" :sint32 :pointer :pointer :uint64 :pointer)
      ("rsvg_handle_render_document" :sint32 :pointer :pointer :pointer :pointer))
     ("libgobject-2.0.so.0" ("g_object_unref" :void :pointer))
     ("libcairo.so.2"
      ("cairo_image_surface_create_for_data" :pointer :pointer :sint32 :sint32 :sint32 :sint32)
      ("cairo_surface_destroy" :void :pointer)
      ("cairo_surface_flush" :void :pointer)
      ("cairo_create" :pointer :pointer)
      ("cairo_destroy" :void :pointer)
      ("cairo_status" :sint32 :pointer)
      ("cairo_set_source_rgb" :void :pointer :double :double :double)
      ("cairo_paint" :void :pointer)))))

(defvar emacs-cc-image-2--available nil)
(defvar emacs-cc-image-2--calls nil)

(defun emacs-cc-image-2--available-p (type)
  (let ((externs (cdr (assq type emacs-cc-image-2--externs)))
        (known (assq type emacs-cc-image-2--available)))
    (when externs
      (if known (cdr known)
        (let ((available
               (condition-case nil
                   (when (and (eq system-type 'gnu/linux)
                              (require 'nl-ffi nil t)
                              (require 'nl-ffi-memory nil t)
                              (nl-ffi-memory--supported-p)
                              (fboundp 'ptr-write-bytes)
                              (fboundp 'ptr-read-bytes))
                     (dolist (library externs)
                       (let ((soname (ffi:library (car library))))
                         (dolist (row (cdr library))
                           (let ((name (car row)) (result (cadr row)) (args (cddr row)))
                             (if (> (length args) 6)
                                 (progn (require 'nl-ffi-libffi)
                                        (nl-ffi-libffi-prepare soname name result args))
                               (unless (> (nl-ffi--symbol-address-in-library
                                           (nl-ffi-library-handle soname) name) 0)
                                 (error "Missing image extern %s" name)))
                             (push (cons name (cons soname (cdr row)))
                                   emacs-cc-image-2--calls)))))
                     (or (not (eq type 'jpeg))
                         (let ((loader (emacs-cc-image-2--jpeg-loader)))
                           (when (> loader 0)
                             (unwind-protect t
                               (emacs-cc-image-2--call "gdk_pixbuf_loader_close" loader 0)
                               (emacs-cc-image-2--call "g_object_unref" loader))))))
                 (error nil))))
          (push (cons type available) emacs-cc-image-2--available)
          available)))))

(defun emacs-cc-image-2--call (name &rest values)
  (let* ((row (cdr (assoc name emacs-cc-image-2--calls)))
         (library (car row))
         (result (cadr row))
         (types (cddr row)))
    (unless row (error "Unregistered image extern %s" name))
    (if (> (length types) 6)
        (apply #'nl-ffi-libffi-call library name result types values)
      (apply #'nl-ffi-compat-call library name (vconcat (cdr row)) values))))

(defmacro emacs-cc-image-2--with-bytes (binding &rest body)
  "Bind (ADDRESS COUNT) to owned zeroed foreign storage while running BODY."
  (declare (indent 1))
  (let ((owner (make-symbol "owner")))
    (list 'let* (list (list owner (list 'nl-ffi-memory-allocate (cadr binding)))
                      (list (car binding) (list 'nl-ffi-memory-address owner)))
          (list 'unwind-protect (cons 'progn body) (list 'nl-ffi-memory-release owner)))))

(defun emacs-cc-image-2--copy-out (address length)
  (ptr-read-bytes address length))

(defun emacs-cc-image-2--copy-in (address bytes)
  (ptr-write-bytes address bytes))

(defun emacs-cc-image-2--stride (size)
  (let ((stride (* 4 (car size))))
    (unless (and (> stride 0) (> (cdr size) 0)
                 (<= (* stride (cdr size)) emacs-cc-image-1--cache-byte-limit))
      (error "Image dimensions exceed the surface limit"))
    stride))

(defun emacs-cc-image-2--surface (size stride pixels)
  (vector (car size) (cdr size) stride 'cairo-argb32
          (emacs-cc-image-2--copy-out pixels (* stride (cdr size)))))

(defun emacs-cc-image-2--u32 (address offset)
  (emacs-cc-image-1--uint (emacs-cc-image-2--copy-out (+ address offset) 4) 0 4 t))

(defun emacs-cc-image-2--decode-png (data size _spec _frame)
  (let ((stride (emacs-cc-image-2--stride size)))
    (emacs-cc-image-2--with-bytes (input (length data))
				  (emacs-cc-image-2--copy-in input data)
				  ;; png_image v1 on LP64: control pointer, u32 version/size/format.
				  (emacs-cc-image-2--with-bytes (image 104)
								(ptr-write-u32 image 8 1)
								(unwind-protect
								    (when (and (= 1 (emacs-cc-image-2--call "png_image_begin_read_from_memory"
													    image input (length data)))
									       (= (car size) (emacs-cc-image-2--u32 image 12))
									       (= (cdr size) (emacs-cc-image-2--u32 image 16)))
								      ;; PNG_FORMAT_BGRA | PNG_FORMAT_FLAG_ASSOCIATED_ALPHA.
								      (ptr-write-u32 image 20 83)
								      (emacs-cc-image-2--with-bytes (pixels (* stride (cdr size)))
												    (when (= 1 (emacs-cc-image-2--call "png_image_finish_read"
																       image 0 pixels stride 0))
												      (emacs-cc-image-2--surface size stride pixels))))
								  (emacs-cc-image-2--call "png_image_free" image))))))

(defconst emacs-cc-image-2--pixman-argb32 537036936)
(defconst emacs-cc-image-2--pixman-rgb24 402851976)
(defconst emacs-cc-image-2--pixman-indexed8 134479872)

(defun emacs-cc-image-2--jpeg-loader ()
  (emacs-cc-image-2--with-bytes (name 5)
				(emacs-cc-image-2--copy-in name "jpeg")
				(emacs-cc-image-2--call "gdk_pixbuf_loader_new_with_type" name 0)))

(defun emacs-cc-image-2--jpeg-to-surface (pixbuf size stride)
  (let* ((width (car size)) (height (cdr size))
         (rgb (emacs-cc-image-2--call "gdk_pixbuf_get_pixels" pixbuf))
         (rowstride (emacs-cc-image-2--call "gdk_pixbuf_get_rowstride" pixbuf))
         (source (emacs-cc-image-2--call "pixman_image_create_bits"
                                         emacs-cc-image-2--pixman-rgb24 width height rgb rowstride)))
    (when (> source 0)
      (unwind-protect
          (emacs-cc-image-2--with-bytes (pixels (* stride height))
					(let ((target (emacs-cc-image-2--call "pixman_image_create_bits"
									      emacs-cc-image-2--pixman-argb32
									      width height pixels stride)))
					  (when (> target 0)
					    (unwind-protect
						(progn
						  (emacs-cc-image-2--call "pixman_image_composite32" 1 source 0 target
									  0 0 0 0 0 0 width height)
						  (emacs-cc-image-2--surface size stride pixels))
					      (emacs-cc-image-2--call "pixman_image_unref" target)))))
        (emacs-cc-image-2--call "pixman_image_unref" source)))))

(defun emacs-cc-image-2--decode-jpeg (data size _spec _frame)
  (let ((stride (emacs-cc-image-2--stride size))
        (loader (emacs-cc-image-2--jpeg-loader)))
    (when (> loader 0)
      (let ((closed nil))
        (unwind-protect
            (emacs-cc-image-2--with-bytes (input (length data))
					  (emacs-cc-image-2--copy-in input data)
					  (when (= 1 (emacs-cc-image-2--call "gdk_pixbuf_loader_write"
									     loader input (length data) 0))
					    (setq closed t)
					    (when (= 1 (emacs-cc-image-2--call "gdk_pixbuf_loader_close" loader 0))
					      (let ((pixbuf (emacs-cc-image-2--call "gdk_pixbuf_loader_get_pixbuf" loader)))
						(when (and (> pixbuf 0)
							   (= 3 (emacs-cc-image-2--call "gdk_pixbuf_get_n_channels" pixbuf))
							   (= (car size) (emacs-cc-image-2--call "gdk_pixbuf_get_width" pixbuf))
							   (= (cdr size) (emacs-cc-image-2--call "gdk_pixbuf_get_height" pixbuf)))
						  (emacs-cc-image-2--jpeg-to-surface pixbuf size stride))))))
          (unless closed (emacs-cc-image-2--call "gdk_pixbuf_loader_close" loader 0))
          (emacs-cc-image-2--call "g_object_unref" loader))))))

(defun emacs-cc-image-2--decode-svg (data size spec frame)
  (let* ((size (cons (ceiling (car size)) (ceiling (cdr size))))
         (stride (emacs-cc-image-2--stride size))
         (colors (emacs-cc-image-1--bitmap-colors spec frame))
         (fg (car colors))
         (bg (cdr colors))
         (style (format "svg { color: #%02x%02x%02x; }"
                        (aref fg 2) (aref fg 1) (aref fg 0))))
    (emacs-cc-image-2--with-bytes (input (length data))
				  (emacs-cc-image-2--copy-in input data)
				  (let ((handle (emacs-cc-image-2--call "rsvg_handle_new_from_data" input (length data) 0)))
				    (when (> handle 0)
				      (unwind-protect
					  (emacs-cc-image-2--with-bytes (pixels (* stride (cdr size)))
									(let ((surface (emacs-cc-image-2--call
											"cairo_image_surface_create_for_data"
											pixels 0 (car size) (cdr size) stride)))
									  (unwind-protect
									      (let ((cr (emacs-cc-image-2--call "cairo_create" surface)))
										(unwind-protect
										    (progn
										      (emacs-cc-image-2--call "cairo_set_source_rgb" cr
													      (/ (aref bg 2) 255.0)
													      (/ (aref bg 1) 255.0)
													      (/ (aref bg 0) 255.0))
										      (emacs-cc-image-2--call "cairo_paint" cr)
										      (emacs-cc-image-2--with-bytes (css (length style))
														    (emacs-cc-image-2--copy-in css style)
														    (emacs-cc-image-2--call "rsvg_handle_set_stylesheet"
																	    handle css (length style) 0))
										      (require 'nl-ffi-libffi)
										      (emacs-cc-image-2--with-bytes (viewport 32)
														    (nl-ffi-libffi--write-double viewport 16 (car size))
														    (nl-ffi-libffi--write-double viewport 24 (cdr size))
														    (when (and (= 1 (emacs-cc-image-2--call
																     "rsvg_handle_render_document"
																     handle cr viewport 0))
															       (= 0 (emacs-cc-image-2--call "cairo_status" cr)))
														      (emacs-cc-image-2--call "cairo_surface_flush" surface)
														      (emacs-cc-image-2--surface size stride pixels))))
										  (emacs-cc-image-2--call "cairo_destroy" cr)))
									    (emacs-cc-image-2--call "cairo_surface_destroy" surface))))
					(emacs-cc-image-2--call "g_object_unref" handle)))))))

(defun emacs-cc-image-2--gif-subblocks (data offset)
  (let ((limit (length data)))
    (while (and (< offset limit) (> (aref data offset) 0))
      (setq offset (+ offset 1 (aref data offset))))
    (unless (< offset limit) (emacs-cc-image-1--invalid-data))
    (1+ offset)))

(defun emacs-cc-image-2--gif-check (data size)
  ;; Bound giflib's cumulative raster allocations before DGifSlurp.
  (let* ((flags (aref data 10))
         (offset (+ 13 (if (zerop (logand flags 128)) 0
                         (* 3 (ash 2 (logand flags 7))))))
         (total 0)
         (frames 0)
         (limit (length data)))
    (while (and (< offset limit) (/= (aref data offset) 59))
      (pcase (aref data offset)
        (33 (setq offset (emacs-cc-image-2--gif-subblocks data (+ offset 2))))
        (44 (unless (< (+ offset 10) limit) (emacs-cc-image-1--invalid-data))
            (let ((left (emacs-cc-image-1--uint data (+ offset 1) 2 t))
                  (top (emacs-cc-image-1--uint data (+ offset 3) 2 t))
                  (width (emacs-cc-image-1--uint data (+ offset 5) 2 t))
                  (height (emacs-cc-image-1--uint data (+ offset 7) 2 t))
                  (table (aref data (+ offset 9))))
              (setq total (+ total (* width height)) frames (1+ frames))
              (unless (and (> width 0) (> height 0)
                           (<= (+ left width) (car size)) (<= (+ top height) (cdr size))
                           (<= total emacs-cc-image-1--cache-byte-limit) (<= frames 4096))
                (emacs-cc-image-1--invalid-data))
              (setq offset (emacs-cc-image-2--gif-subblocks
                            data (+ offset 11 (if (zerop (logand table 128)) 0
                                                (* 3 (ash 2 (logand table 7)))))))))
        (_ (emacs-cc-image-1--invalid-data))))
    (unless (and (< offset limit) (> frames 0)) (emacs-cc-image-1--invalid-data))
    frames))

(defun emacs-cc-image-2--pixel-word (pixel)
  (emacs-cc-image-1--uint pixel 0 4 t))

(defun emacs-cc-image-2--gif-palette (palette map transparent replacement)
  ;; ColorMapObject contains at most 256 RGB triples. The image raster
  ;; itself stays indexed until pixman expands it in bulk.
  (let ((count (if (> map 0) (emacs-cc-image-2--u32 map 0) 0))
        (colors (if (> map 0) (ptr-read-u64 map 16) 0)))
    (unless (and (<= 1 count 256) (> colors 0)) (emacs-cc-image-1--invalid-data))
    (ptr-write-u32 palette 0 1)
    (dotimes (i count)
      (ptr-write-u32 palette (+ 4 (* i 4))
                     (if (= i transparent) replacement
                       (+ 4278190080 (ash (ptr-read-u8 colors (* i 3)) 16)
                          (ash (ptr-read-u8 colors (+ 1 (* i 3))) 8)
                          (ptr-read-u8 colors (+ 2 (* i 3)))))))))

(defun emacs-cc-image-2--gif-composite (gif frame target index background)
  ;; giflib 5 LP64: SavedImage is 56 bytes; ImageDesc is its prefix.
  (let* ((saved (+ (ptr-read-u64 gif 72) (* index 56)))
         (left (emacs-cc-image-2--u32 saved 0))
         (top (emacs-cc-image-2--u32 saved 4))
         (width (emacs-cc-image-2--u32 saved 8))
         (height (emacs-cc-image-2--u32 saved 12))
         (local (ptr-read-u64 saved 24))
         (map (if (> local 0) local (ptr-read-u64 gif 24)))
         (raster (ptr-read-u64 saved 32))
         (stride (* 4 (/ (+ width 3) 4)))
         (delay 0))
    (unless (> raster 0) (emacs-cc-image-1--invalid-data))
    (emacs-cc-image-2--with-bytes (gcb 16)
				  (let* ((valid (= 1 (emacs-cc-image-2--call "DGifSavedExtensionToGCB" gif index gcb)))
					 (transparent (if valid (emacs-cc-image-2--u32 gcb 12) -1))
					 (disposal (if valid (emacs-cc-image-2--u32 gcb 0) 0))
					 ;; Match GNU: first frame uses background for transparent pixels.
					 (replace (or (= index 0) (not (memq disposal '(0 1 3))))))
				    (when valid (setq delay (emacs-cc-image-2--u32 gcb 8)))
				    (emacs-cc-image-2--with-bytes (palette 33796)
								  (emacs-cc-image-2--gif-palette palette map transparent (if replace background 0))
								  (emacs-cc-image-2--with-bytes (rows (* stride height))
												(if (= width stride)
												    (emacs-cc-image-2--copy-in rows (emacs-cc-image-2--copy-out raster (* width height)))
												  (dotimes (y height)
												    (emacs-cc-image-2--copy-in (+ rows (* stride y))
															       (emacs-cc-image-2--copy-out (+ raster (* width y)) width))))
												(let ((source (emacs-cc-image-2--call "pixman_image_create_bits"
																      emacs-cc-image-2--pixman-indexed8
																      width height rows stride)))
												  (unless (> source 0) (error "Cannot allocate indexed image"))
												  (unwind-protect
												      (progn
													(emacs-cc-image-2--call "pixman_image_set_indexed" source palette)
													(emacs-cc-image-2--call "pixman_image_composite32" 3 source 0 target
																0 0 0 0 left top width height))
												    (emacs-cc-image-2--call "pixman_image_unref" source)))))))
    (when (= index frame) delay)))

(defun emacs-cc-image-2--decode-gif (data size spec frame)
  (let* ((stride (emacs-cc-image-2--stride size))
         (count (emacs-cc-image-2--gif-check data size))
         (index (or (plist-get (cdr spec) :index) 0))
         (bg (cdr (emacs-cc-image-1--bitmap-colors spec frame)))
         (background (emacs-cc-image-2--pixel-word bg)))
    (unless (and (natnump index) (< index count)) (emacs-cc-image-1--invalid-data))
    ;; giflib file input gives us checked callbacks without a Lisp trampoline.
    (let ((path (make-temp-file "nelisp-gif-")))
      (unwind-protect
          (progn
            (let ((coding-system-for-write 'no-conversion))
              (write-region data nil path nil 'silent))
            (let ((path-bytes (encode-coding-string
                               path (and (boundp 'file-name-coding-system)
                                         file-name-coding-system))))
              (emacs-cc-image-2--with-bytes (name (1+ (string-bytes path-bytes)))
					    (emacs-cc-image-2--copy-in name path-bytes)
					    (let ((gif (emacs-cc-image-2--call "DGifOpenFileName" name 0)))
					      (when (> gif 0)
						(unwind-protect
						    (when (= 1 (emacs-cc-image-2--call "DGifSlurp" gif))
						      (emacs-cc-image-2--with-bytes (pixels (* stride (cdr size)))
										    (let* ((target (emacs-cc-image-2--call "pixman_image_create_bits"
															   emacs-cc-image-2--pixman-argb32
															   (car size) (cdr size) pixels stride))
											   delay)
										      (when (> target 0)
											(unwind-protect
											    (progn
											      ;; The frame background may differ from the :background
											      ;; used for transparent entries in the local palette.
											      (unless (= 1 (emacs-cc-image-2--call "pixman_fill" pixels
																   (car size) 32 0 0
																   (car size) (cdr size)
																   background))
												(error "Cannot initialize GIF canvas"))
											      (dotimes (i (1+ index))
												(setq delay (emacs-cc-image-2--gif-composite gif index target i background)))
											      (cons (emacs-cc-image-2--surface size stride pixels)
												    (when (> count 1)
												      (list 'count count 'delay (/ (or delay 0) 100.0)))))
											  (emacs-cc-image-2--call "pixman_image_unref" target))))))
						  (emacs-cc-image-2--call "DGifCloseFile" gif 0)))))))
        (delete-file path)))))

(provide 'emacs-cc-image-2)
