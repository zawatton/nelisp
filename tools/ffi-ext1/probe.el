;;; probe.el --- Process-isolated external FFI census fixture -*- lexical-binding: t; -*-

(load "packages/nl-ffi/src/nl-ffi.el")

(defun f0-log (&rest fields)
  (princ "F0 ")
  (prin1 fields)
  (terpri))

(defun f0-call (symbol signature &rest args)
  (f0-log 'calling symbol)
  (apply #'nl-ffi-compat-call f0-library symbol signature args))

(defun f0-check (expected actual)
  (unless (equal expected actual)
    (error "Expected %S, got %S" expected actual)))

(defun f0-pointer (value)
  (unless (> value 0) (error "Unexpected null or negative pointer: %S" value))
  value)

(defun f0-buffer (size)
  (let ((buffer (alloc-bytes size 8)))
    (dotimes (i size) (ptr-write-u8 buffer i 0))
    buffer))

(defun f0-bytes (bytes)
  (let ((buffer (f0-buffer (length bytes))))
    (dotimes (i (length bytes)) (ptr-write-u8 buffer i (aref bytes i)))
    buffer))

(defun f0-refuses (expected symbol signature &rest args)
  (let ((actual (condition-case err
                    (progn (apply #'f0-call symbol signature args) nil)
                  (nl-ffi-error err))))
    (f0-check expected (car actual))
    (f0-log 'refused actual)))

(defun f0-gateway-handler (arg)
  (garbage-collect)
  (1+ arg))

(defun f0-gateway ()
  (load "lisp/nelisp-native-load.el")
  (let* ((env (nelisp--native-env))
         (marker (nelisp-native-load--pin-begin env)))
    (unwind-protect
        (let* ((fn (nelisp--native-pin-copy env marker 'f0-gateway-handler))
               (arg (nelisp-native-load--pin-reserve env marker))
               (out (nelisp-native-load--pin-reserve env marker))
               (gateway (nelisp-native-load--symbol-addr "wf_bytecode_call_gateway"))
               (push-signature [:uint64 :uint64 :uint64 :uint64 :uint64 :uint64 :sint64])
               (callback (f0-pointer (nl-ffi--resolve-via-dlsym "nelisp_eln_random_callback"))))
          (ffi:library f0-control)
          (dolist (argc '(1 0))
            (let ((token (f0-pointer (f0-call "nelisp_p5_callback_context_push" push-signature
                                             gateway env fn arg out argc))))
              ;; The adapter accepts a GNU-tagged fixnum (41 << 2) | 2.
              (f0-check (if (= argc 1) 170 166)
                        (f0-call "f0_raw_callback" [:sint64 :pointer :sint64] callback 166))
              (f0-check (if (= argc 1) 0 1)
                        (f0-call "nelisp_p5_callback_context_status" [:uint64 :uint64] token))
              (when (= argc 1)
                (f0-check 42 (nelisp-native-load-unbox out env marker)))
              (f0-check 1 (f0-call "nelisp_p5_callback_context_pop" [:uint64 :uint64] token)))))
      (nelisp-native-load--pin-end env marker))))

(defun f0-exercise ()
  (cond
   ((equal f0-case "xml")
    (dolist (entry '("xmlReadMemory" "htmlReadMemory"))
      (let* ((input "<p>F0</p>")
             (doc (f0-pointer
                   (f0-call entry [:pointer :pointer :sint32 :pointer :pointer :sint32]
                            input (length input) nil nil 0))))
        (f0-pointer (f0-call "xmlDocGetRootElement" [:pointer :pointer] doc))
        (f0-call "xmlFreeDoc" [:void :pointer] doc))))
   ((equal f0-case "tls")
    (f0-pointer (f0-call "gnutls_check_version" [:pointer :pointer] "3.0.0"))
    (f0-check 0 (f0-call "gnutls_global_init" [:sint32]))
    (let ((out (f0-buffer 16)))
      (f0-check 0 (f0-call "gnutls_init" [:sint32 :pointer :uint32] out 2))
      (f0-check 0 (f0-call "gnutls_certificate_allocate_credentials" [:sint32 :pointer] (+ out 8)))
      (let ((session (f0-pointer (ptr-read-u64 out 0)))
            (credentials (f0-pointer (ptr-read-u64 out 8))))
        (f0-check 0 (f0-call "gnutls_priority_set_direct" [:sint32 :pointer :pointer :pointer]
                            session "NORMAL" nil))
        (f0-check 0 (f0-call "gnutls_credentials_set" [:sint32 :pointer :sint32 :pointer]
                            session 1 credentials))
        (f0-call "gnutls_deinit" [:void :pointer] session)
        (f0-call "gnutls_certificate_free_credentials" [:void :pointer] credentials)))
    (f0-call "gnutls_global_deinit" [:void]))
   ((equal f0-case "svg")
    (let ((svg "<svg xmlns='http://www.w3.org/2000/svg' width='2' height='3'/>")
          (handle (f0-pointer (f0-call "rsvg_handle_new" [:pointer])))
          (size (f0-buffer 16)))
      (f0-call "rsvg_handle_set_dpi_x_y" [:void :pointer :double :double] handle 96.0 96.0)
      (f0-check 1 (f0-call "rsvg_handle_write" [:sint32 :pointer :pointer :uint64 :pointer]
                          handle svg (length svg) nil))
      (f0-check 1 (f0-call "rsvg_handle_close" [:sint32 :pointer :pointer] handle nil))
      (f0-check 1 (f0-call "rsvg_handle_get_intrinsic_size_in_pixels"
                          [:sint32 :pointer :pointer :pointer] handle size (+ size 8)))
      (f0-check '(0 #x40000000 0 #x40080000)
                (list (ptr-read-u32 size 0) (ptr-read-u32 size 4)
                      (ptr-read-u32 size 8) (ptr-read-u32 size 12)))
      (f0-refuses 'nl-ffi-too-many-arguments "rsvg_handle_get_intrinsic_dimensions"
                  [:void :pointer :pointer :pointer :pointer :pointer :pointer :pointer]
                  handle nil nil nil nil nil nil)
      (let ((pixbuf (f0-pointer (f0-call "rsvg_handle_get_pixbuf" [:pointer :pointer] handle))))
        (f0-call "g_object_unref" [:void :pointer] pixbuf))
      (f0-call "g_object_unref" [:void :pointer] handle)))
   ((equal f0-case "png")
    (let* ((version (f0-pointer (f0-call "png_get_libpng_ver" [:pointer :pointer] nil)))
           (png (f0-pointer (f0-call "png_create_read_struct"
                                     [:pointer :pointer :pointer :pointer :pointer]
                                     version nil nil nil)))
           (out (f0-buffer 16))
           (info (f0-pointer (f0-call "png_create_info_struct" [:pointer :pointer] png))))
      (f0-check 0 (f0-call "png_sig_cmp" [:sint32 :pointer :uint64 :uint64]
                          (f0-bytes [137 80 78 71 13 10 26 10]) 0 8))
      (f0-call "png_set_gamma" [:void :pointer :double :double] png 2.2 0.45455)
      (ffi:library f0-control)
      (let* ((bytes [137 80 78 71 13 10 26 10 0 0 0 13 73 72 68 82 0 0 0 1 0 0 0 1
                      8 0 0 0 0 58 126 155 85 0 0 0 10 73 68 65 84 120 156 99 96 0 0
                      0 2 0 1 72 175 164 113 0 0 0 0 73 69 78 68 174 66 96 130])
             (input (f0-bytes bytes))
             (row (f0-buffer 16)))
        (f0-call "f0_fixture_input" [:void :pointer :uint64] input (length bytes))
        (f0-call "png_set_read_fn" [:void :pointer :pointer :pointer] png nil
                 (f0-pointer (nl-ffi--resolve-via-dlsym "f0_png_read")))
        (f0-call "png_read_info" [:void :pointer :pointer] png info)
        (f0-refuses 'nl-ffi-too-many-arguments "png_get_IHDR"
                    [:uint32 :pointer :pointer :pointer :pointer :pointer :pointer :pointer :pointer :pointer]
                    png info out (+ out 4) (+ out 8) (+ out 12) nil nil nil)
        (ptr-write-u64 row 0 (+ row 8))
        (f0-call "png_read_image" [:void :pointer :pointer] png row)
        (f0-check 0 (ptr-read-u8 row 8)))
      (ptr-write-u64 out 0 png)
      (ptr-write-u64 out 8 info)
      (f0-call "png_destroy_read_struct" [:void :pointer :pointer :pointer] out (+ out 8) nil)))
   ((equal f0-case "jpeg")
    (let ((errors (f0-buffer 4096)))
      (f0-check errors (f0-call "jpeg_std_error" [:pointer :pointer] errors))
      (if (string-suffix-p "/libjpeg.so.62.3.0" f0-library)
          ;; Debian libjpeg-turbo ABI 62 on x86-64. This build's
          ;; jpeg_CreateDecompress checks the version 62 and size 0x278.
          ;; Only the leading error-manager pointer is written directly.
          (let ((decoder (f0-buffer 632))
                (input (f0-bytes f0-jpeg))
                (row (f0-buffer 16)))
            (ptr-write-u64 decoder 0 errors)
            (f0-call "jpeg_CreateDecompress" [:void :pointer :sint32 :uint64] decoder 62 632)
            (f0-call "jpeg_mem_src" [:void :pointer :pointer :uint64] decoder input (length f0-jpeg))
            (f0-check 1 (f0-call "jpeg_read_header" [:sint32 :pointer :sint32] decoder 1))
            (f0-check 1 (f0-call "jpeg_start_decompress" [:sint32 :pointer] decoder))
            (ptr-write-u64 row 0 (+ row 8))
            (f0-check 1 (f0-call "jpeg_read_scanlines" [:uint32 :pointer :pointer :uint32] decoder row 1))
            (f0-check 57 (ptr-read-u8 row 8))
            (f0-check 1 (f0-call "jpeg_finish_decompress" [:sint32 :pointer] decoder))
            (f0-call "jpeg_destroy_decompress" [:void :pointer] decoder))
        (f0-log 'skipped 'jpeg-decode 'unverified-struct-abi))))
   ((member f0-case '("webp" "webp-demux"))
    ;; RIFF WebP, lossless, 1x1 transparent pixel.
    (let* ((bytes [82 73 70 70 26 0 0 0 87 69 66 80 86 80 56 76 13 0 0 0
                    47 0 0 0 16 7 16 17 17 136 136 254 7 0])
           (input (f0-bytes bytes))
           (output (f0-buffer 32)))
      (if (equal f0-case "webp")
          (progn
            (f0-check 1 (f0-call "WebPGetInfo" [:sint32 :pointer :uint64 :pointer :pointer]
                                input (length bytes) output (+ output 4)))
            (f0-check 1 (ptr-read-u32 output 0))
            (f0-check 1 (ptr-read-u32 output 4))
            (let ((pixels (f0-pointer
                           (f0-call "WebPDecodeRGBA" [:pointer :pointer :uint64 :pointer :pointer]
                                    input (length bytes) output (+ output 4)))))
              (f0-check 1 (ptr-read-u32 output 0))
              (f0-check 1 (ptr-read-u32 output 4))
              (f0-check 0 (ptr-read-u8 pixels 3))
              (f0-call "WebPFree" [:void :pointer] pixels)))
        ;; WebPData { const uint8_t *bytes; size_t size; }; demux ABI 0x0107.
        (ptr-write-u64 output 0 input)
        (ptr-write-u64 output 8 (length bytes))
        (let ((demux (f0-pointer (f0-call "WebPDemuxInternal" [:pointer :pointer :sint32 :pointer :sint32]
                                         output 0 nil #x0107))))
          (f0-check 1 (f0-call "WebPDemuxGetI" [:uint32 :pointer :sint32] demux 3))
          (f0-call "WebPDemuxDelete" [:void :pointer] demux))
        (let ((anim (f0-pointer
                     (f0-call "WebPAnimDecoderNewInternal" [:pointer :pointer :pointer :sint32]
                              output nil #x0107)))
              (info (f0-buffer 36))
              (frame (f0-buffer 16)))
          (f0-check 1 (f0-call "WebPAnimDecoderGetInfo" [:sint32 :pointer :pointer] anim info))
          (f0-check 1 (ptr-read-u32 info 0))
          (f0-check 1 (ptr-read-u32 info 4))
          (f0-check 1 (f0-call "WebPAnimDecoderGetNext" [:sint32 :pointer :pointer :pointer]
                              anim frame (+ frame 8)))
          (f0-pointer (ptr-read-u64 frame 0))
          (f0-call "WebPAnimDecoderDelete" [:void :pointer] anim)))))
   ((equal f0-case "gif")
    (let* ((status (f0-buffer 4))
           (gif (f0-pointer (f0-call "DGifOpenFileName" [:pointer :pointer :pointer]
                                     f0-input status))))
      (f0-check 1 (f0-call "DGifSlurp" [:sint32 :pointer] gif))
      (f0-check 1 (f0-call "DGifCloseFile" [:sint32 :pointer :pointer] gif status))
      (ffi:library f0-control)
      (let* ((bytes [71 73 70 56 57 97 1 0 1 0 128 0 0 0 0 0 255 255 255 33 249 4 1 0 0 0 0
                      44 0 0 0 0 1 0 1 0 0 2 2 68 1 0 59])
             (input (f0-bytes bytes))
             (read (f0-pointer (nl-ffi--resolve-via-dlsym "f0_gif_read"))))
        (f0-call "f0_fixture_input" [:void :pointer :uint64] input (length bytes))
        (setq gif (f0-pointer (f0-call "DGifOpen" [:pointer :pointer :pointer :pointer]
                                      nil read status)))
        (f0-check 1 (f0-call "DGifSlurp" [:sint32 :pointer] gif))
        (f0-check 1 (f0-call "DGifCloseFile" [:sint32 :pointer :pointer] gif status)))))
   ((equal f0-case "zlib")
    ;; x86-64 LP64 z_stream (112 bytes), with zalloc/zfree omitted.
    (let* ((input (f0-bytes [120 156 115 51 0 0 0 190 0 119]))
           (output (f0-buffer 16))
           (stream (f0-buffer 112))
           (version (f0-pointer (f0-call "zlibVersion" [:pointer]))))
      (ptr-write-u64 stream 0 input)
      (ptr-write-u32 stream 8 10)
      (ptr-write-u64 stream 24 output)
      (ptr-write-u32 stream 32 16)
      (f0-check 0 (f0-call "inflateInit2_" [:sint32 :pointer :sint32 :pointer :sint32]
                          stream 15 version 112))
      (f0-check 1 (f0-call "inflate" [:sint32 :pointer :sint32] stream 4))
      (f0-check 70 (ptr-read-u8 output 0))
      (f0-check 48 (ptr-read-u8 output 1))
      (f0-check 0 (f0-call "inflateEnd" [:sint32 :pointer] stream))))
   ((equal f0-case "sqlite")
    (let ((out (f0-buffer 16)))
      (f0-check 0 (f0-call "sqlite3_open_v2" [:sint32 :pointer :pointer :sint32 :pointer]
                          ":memory:" out 6 nil))
      (let ((db (f0-pointer (ptr-read-u64 out 0))))
        (f0-check 0 (f0-call "sqlite3_prepare_v2"
                            [:sint32 :pointer :pointer :sint32 :pointer :pointer]
                            db "SELECT ?1" -1 (+ out 8) nil))
        (let ((stmt (f0-pointer (ptr-read-u64 out 8))))
          (f0-check 0 (f0-call "sqlite3_bind_double" [:sint32 :pointer :sint32 :double] stmt 1 2.5))
          (f0-check 100 (f0-call "sqlite3_step" [:sint32 :pointer] stmt))
          (f0-check 2.5 (f0-call "sqlite3_column_double" [:double :pointer :sint32] stmt 0))
          (f0-check 0 (f0-call "sqlite3_finalize" [:sint32 :pointer] stmt)))
        (f0-check 0 (f0-call "sqlite3_close" [:sint32 :pointer] db)))))
   ((equal f0-case "tree-sitter")
    (let ((parser (f0-pointer (f0-call "ts_parser_new" [:pointer]))))
      (f0-call "ts_parser_delete" [:void :pointer] parser)))
   ((equal f0-case "harfbuzz")
    (let* ((buf (f0-pointer (f0-call "hb_buffer_create" [:pointer])))
           (blob (f0-pointer (f0-call "hb_blob_create_from_file" [:pointer :pointer]
                                      "/usr/share/fonts/truetype/dejavu/DejaVuSans.ttf")))
           (face (f0-pointer (f0-call "hb_face_create" [:pointer :pointer :uint32] blob 0)))
           (font (f0-pointer (f0-call "hb_font_create" [:pointer :pointer] face)))
           (count (f0-buffer 4)))
      (f0-call "hb_ot_font_set_funcs" [:void :pointer] font)
      (f0-call "hb_buffer_add_utf8" [:void :pointer :pointer :sint32 :uint32 :sint32] buf "ab" 2 0 2)
      (f0-call "hb_buffer_guess_segment_properties" [:void :pointer] buf)
      (f0-call "hb_shape" [:void :pointer :pointer :pointer :uint32] font buf nil 0)
      (let ((infos (f0-pointer (f0-call "hb_buffer_get_glyph_infos" [:pointer :pointer :pointer]
                                       buf count))))
        (f0-check 2 (ptr-read-u32 count 0))
        (f0-pointer (ptr-read-u32 infos 0)))
      (f0-call "hb_buffer_destroy" [:void :pointer] buf)
      (f0-call "hb_font_destroy" [:void :pointer] font)
      (f0-call "hb_face_destroy" [:void :pointer] face)
      (f0-call "hb_blob_destroy" [:void :pointer] blob)))
   ((equal f0-case "fontconfig")
    (let ((pattern (f0-pointer (f0-call "FcNameParse" [:pointer :pointer] "sans")))
          (out (f0-buffer 8)))
      (f0-check 1 (f0-call "FcPatternAddDouble" [:sint32 :pointer :pointer :double] pattern "size" 12.5))
      (f0-check 0 (f0-call "FcPatternGetString" [:sint32 :pointer :pointer :sint32 :pointer]
                          pattern "family" 0 out))
      (f0-check "sans" (nl-ffi-get-string (ptr-read-u64 out 0)))
      (f0-check 1 (f0-call "FcConfigSubstitute" [:sint32 :pointer :pointer :sint32] nil pattern 0))
      (f0-call "FcDefaultSubstitute" [:void :pointer] pattern)
      (let ((match (f0-pointer (f0-call "FcFontMatch" [:pointer :pointer :pointer :pointer]
                                       nil pattern out))))
        (f0-check 0 (ptr-read-u32 out 0))
        (f0-check 0 (f0-call "FcPatternGetString" [:sint32 :pointer :pointer :sint32 :pointer]
                            match "file" 0 out))
        (f0-pointer (ptr-read-u64 out 0))
        (f0-call "FcPatternDestroy" [:void :pointer] match))
      (f0-call "FcPatternDestroy" [:void :pointer] pattern)))
   ((equal f0-case "freetype")
    (let ((out (f0-buffer 16)))
      (f0-check 0 (f0-call "FT_Init_FreeType" [:sint32 :pointer] out))
      (let ((library (f0-pointer (ptr-read-u64 out 0))))
        (f0-check 0 (f0-call "FT_New_Face" [:sint32 :pointer :pointer :sint64 :pointer]
                            library "/usr/share/fonts/truetype/dejavu/DejaVuSans.ttf" 0 (+ out 8)))
        (let ((face (f0-pointer (ptr-read-u64 out 8))))
          (f0-check 0 (f0-call "FT_Set_Pixel_Sizes" [:sint32 :pointer :uint32 :uint32] face 0 12))
          (let ((glyph (f0-pointer (f0-call "FT_Get_Char_Index" [:uint32 :pointer :uint64] face 65))))
            (f0-check 0 (f0-call "FT_Load_Glyph" [:sint32 :pointer :uint32 :sint32] face glyph 0)))
          (f0-check 0 (f0-call "FT_Done_Face" [:sint32 :pointer] face)))
        (f0-check 0 (f0-call "FT_Done_FreeType" [:sint32 :pointer] library)))))
   ((equal f0-case "gateway") (f0-gateway))
   ((equal f0-case "control")
    (f0-check 42 (f0-call "f0_relr_value" [:sint32]))
    (f0-check 10 (f0-call "f0_double4" [:sint32 :sint32 :sint32 :sint32 :double] 1 2 3 4.5))
    (f0-refuses 'nl-ffi-dlsym-float-unsupported "f0_float_arg" [:sint32 :float] 1.5)
    (f0-refuses 'nl-ffi-dlsym-float-unsupported "f0_float_return" [:float])
    (f0-refuses 'nl-ffi-dlsym-float-unsupported "f0_double5"
                [:sint32 :sint32 :sint32 :sint32 :sint32 :double] 1 2 3 4 5.5)
    (f0-refuses 'nl-ffi-dlsym-float-unsupported "f0_double6"
                [:sint32 :sint32 :sint32 :sint32 :sint32 :sint32 :double] 1 2 3 4 5 6.5)
    (f0-refuses 'nl-ffi-too-many-arguments "f0_seven"
                [:sint32 :sint32 :sint32 :sint32 :sint32 :sint32 :sint32 :sint32] 1 2 3 4 5 6 7)
    (f0-refuses 'nl-ffi-unknown-type "f0_pair" [:sint32 :struct] nil)
    (f0-refuses 'nl-ffi-unknown-type "f0_varargs" [:sint32 :sint32 :varargs] 1 1.5)
    (f0-check 42 (f0-call "f0_callback" [:sint32 :pointer :sint32]
                         (f0-pointer (nl-ffi--resolve-via-dlsym "f0_increment")) 41)))
   (t (error "Unknown fixture %S" f0-case))))

(let ((opened nil))
  (condition-case err
      (progn
        (f0-log 'opening f0-library)
        (let ((known (cond ((equal f0-case "tls") "libgnutls.so.30")
                           ((equal f0-case "sqlite") "libsqlite3.so.0")
                           ((equal f0-case "freetype") "libfreetype.so.6"))))
          (when known
            (ffi:library known)
            (f0-check nil (nl-ffi-library-handle known))
            (f0-log 'known-soname-without-handle known)))
        (ffi:library f0-library)
        (setq opened t)
        (let ((handle (nl-ffi-library-handle f0-library))
              (missing nil))
          (f0-log 'opened (if (nl-ffi-loader-handle-p handle) 'elf 'dlopen))
          (dolist (symbol f0-symbols)
            (when (zerop (nl-ffi--symbol-address-in-library handle symbol))
              (push symbol missing)))
          (f0-log 'resolved (- (length f0-symbols) (length missing)) (length f0-symbols)
                  'missing (reverse missing)))
        (f0-exercise)
        (f0-log 'pass f0-case))
    (error (f0-log (if opened 'exercise-error 'open-error) err))))
