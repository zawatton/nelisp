;;; emacs-font-ffi.el --- FreeType font metrics over FFI (Doc 06 F1) -*- lexical-binding: t; -*-

;; Copyright (C) 2026 zawatton + Claude

;; This file is part of nelisp-emacs.

;;; Commentary:

;; Doc 06 F1: font metrics through FreeType via the FFI — the GUI blocker
;; (Doc 05 §6).  This module covers the *metrics* half (glyph advance widths,
;; which drive line layout); rasterization + HarfBuzz text shaping are larger
;; follow-ons.  Paralleling how the Rust GTK layer exposes font-* today.
;;
;; Fontconfig and FreeType are accessed through the existing libffi provider.
;; The syscall-only headless reader cannot reach them; under host Emacs or a
;; build without the dynamic libffi API, entry points degrade to nil.
;;
;; Advance is read via `FT_Get_Char_Index' + `FT_Get_Advance' (an out-param,
;; FT_Fixed 16.16) rather than by walking the `FT_GlyphSlot' struct, so no
;; fragile struct-offset reads are needed for the common metric.  Ascender /
;; descender (in `face->size->metrics') do need struct offsets and are left as
;; a follow-up.
;;
;; FreeType C lifecycle mirrored here:
;;   FT_Init_FreeType(&library)
;;   FT_New_Face(library, path, 0, &face)
;;   FT_Set_Pixel_Sizes(face, 0, px)
;;   gi = FT_Get_Char_Index(face, charcode)
;;   FT_Get_Advance(face, gi, FT_LOAD_DEFAULT, &advance)   ; 16.16 fixed
;;   FT_Done_Face(face); FT_Done_FreeType(library)

;;; Code:

(require 'nl-ffi-libffi)
(require 'nl-ffi-memory)

(defconst emacs-font-ffi-libfontconfig "libfontconfig.so.1"
  "Fontconfig SONAME used by the realized XCB font provider.")

(defvar emacs-font-ffi-libfreetype-path
  (or (and (fboundp 'getenv) (getenv "EMACS_FONT_FFI_LIBFREETYPE"))
      "libfreetype.so.6")
  "FreeType library name or path; honors the historical environment override.")

(defvar emacs-font-ffi--available nil)
(defvar emacs-font-ffi--open-fonts nil
  "Live FreeType faces, reference-counted by file/index/pixel-size.")

(defconst emacs-font-ffi-FT_LOAD_DEFAULT 0 "FT_Load flags: default loading.")

(defun emacs-font-ffi-available-p ()
  "Non-nil when the FreeType FFI can be used (needs a libffi nelisp build)."
  (or emacs-font-ffi--available
      (and (fboundp 'nl-ffi-libffi-call)
           (fboundp 'nl-ffi-memory-allocate)
           (fboundp 'nl-ffi-memory-address)
           (fboundp 'nl-ffi-memory-release)
           (fboundp 'ffi:library)
           (condition-case nil
               (progn
                 (ffi:library emacs-font-ffi-libfontconfig)
                 (ffi:library emacs-font-ffi-libfreetype-path)
                 (setq emacs-font-ffi--available t))
             (error nil)))))

(defun emacs-font-ffi--call (func result arguments &rest args)
  "Dispatch FreeType FUNC with RESULT, ARGUMENTS and ARGS through libffi."
  (apply #'nl-ffi-libffi-call emacs-font-ffi-libfreetype-path
         func result arguments args))

(defun emacs-font-ffi--fc-call (func result arguments &rest args)
  "Dispatch Fontconfig FUNC with RESULT, ARGUMENTS and ARGS through libffi."
  (apply #'nl-ffi-libffi-call emacs-font-ffi-libfontconfig func
         result arguments args))

(defun emacs-font-ffi--address (owner)
  "Return the native address of external-memory OWNER."
  (nl-ffi-memory-address owner))

(defun emacs-font-ffi--c-long-size ()
  "Return sizeof (C long) for the supported GUI ABI."
  (if (or (memq system-type '(windows-nt ms-dos))
          (< most-positive-fixnum (ash 1 60)))
      4 8))

(defun emacs-font-ffi--c-long-ffi-type ()
  "Return the libffi scalar type for the platform's C long."
  (if (= (emacs-font-ffi--c-long-size) 8) :sint64 :sint32))

(defun emacs-font-ffi--cstring (string)
  "Allocate UTF-8 NUL-terminated external memory for STRING."
  (nl-ffi-memory-cstring (encode-coding-string string 'utf-8)))

(defun emacs-font-ffi--pattern-string (pattern property)
  "Return PROPERTY string from Fontconfig PATTERN, or nil."
  (let* ((property-owner (emacs-font-ffi--cstring property))
         (out-owner (nl-ffi-memory-allocate 8))
         (status (emacs-font-ffi--fc-call
                  "FcPatternGetString" :sint32
                  '(:pointer :pointer :sint32 :pointer) pattern
                  (emacs-font-ffi--address property-owner) 0
                  (emacs-font-ffi--address out-owner)))
         (address (and (= status 0)
                       (ptr-read-u64 (emacs-font-ffi--address out-owner) 0))))
    (unwind-protect
        (and address (> address 0) (nl-ffi-get-string address))
      (nl-ffi-memory-release property-owner)
      (nl-ffi-memory-release out-owner))))

(defun emacs-font-ffi-fontconfig-match (family foundry charcode)
  "Return Fontconfig's matching font metadata for FAMILY/FOUNDRY/CHARCODE.
The request follows GNU's Xft fallback inputs: live face family and foundry,
plus a charset containing CHARCODE.  Result is (:file PATH :family NAME
:foundry NAME :index INDEX), or nil when no matching face is available.
This returns provider metadata, not an Emacs `font-object'."
  (unless (and (stringp family) (> (length family) 0))
    (signal 'wrong-type-argument (list 'stringp family)))
  (unless (or (null foundry) (stringp foundry))
    (signal 'wrong-type-argument (list '(or null string) foundry)))
  (unless (and (integerp charcode) (<= 0 charcode #x10ffff)
               (not (<= #xd800 charcode #xdfff)))
    (signal 'wrong-type-argument (list 'characterp charcode)))
  (if (not (emacs-font-ffi-available-p)) nil
    (let* ((family-owner (emacs-font-ffi--cstring family))
           (foundry-owner (and foundry (emacs-font-ffi--cstring foundry)))
           (family-key (emacs-font-ffi--cstring "family"))
           (foundry-key (emacs-font-ffi--cstring "foundry"))
           (charset-key (emacs-font-ffi--cstring "charset"))
           (charset 0)
           (result-owner (nl-ffi-memory-allocate 8))
           (pattern 0) (match 0) result)
      (unwind-protect
          (progn
            (unless (= 1 (emacs-font-ffi--fc-call "FcInit" :sint32 nil))
              (error "Fontconfig initialization failed"))
            (setq pattern
                  (emacs-font-ffi--fc-call "FcPatternCreate" :pointer nil))
            (unless (and (integerp pattern) (> pattern 0))
              (error "Fontconfig could not create a request pattern"))
            (unless (= 1 (emacs-font-ffi--fc-call
                          "FcPatternAddString" :sint32
                          '(:pointer :pointer :pointer) pattern
                          (emacs-font-ffi--address family-key)
                          (emacs-font-ffi--address family-owner)))
              (error "Fontconfig rejected font family"))
            (when (and foundry (> (length foundry) 0)
                       (/= 1 (emacs-font-ffi--fc-call
                              "FcPatternAddString" :sint32
                              '(:pointer :pointer :pointer) pattern
                              (emacs-font-ffi--address foundry-key)
                              (emacs-font-ffi--address foundry-owner))))
              (error "Fontconfig rejected font foundry"))
            (setq charset (emacs-font-ffi--fc-call "FcCharSetCreate" :pointer nil))
            (unless (and (integerp charset) (> charset 0)
                         (= 1 (emacs-font-ffi--fc-call
                               "FcCharSetAddChar" :sint32
                               '(:pointer :uint32) charset charcode))
                         (= 1 (emacs-font-ffi--fc-call
                               "FcPatternAddCharSet" :sint32
                               '(:pointer :pointer :pointer) pattern
                               (emacs-font-ffi--address charset-key) charset)))
              (error "Fontconfig rejected requested character"))
            (unless (= 1 (emacs-font-ffi--fc-call
                          "FcConfigSubstitute" :sint32
                          '(:pointer :pointer :sint32) 0 pattern 0))
              (error "Fontconfig could not substitute the request"))
            (emacs-font-ffi--fc-call "FcDefaultSubstitute" :void '(:pointer)
                                     pattern)
            (setq match
                  (emacs-font-ffi--fc-call "FcFontMatch" :pointer
                                           '(:pointer :pointer :pointer) 0 pattern
                                           (emacs-font-ffi--address result-owner)))
            (when (and (integerp match) (> match 0))
              (let ((file (emacs-font-ffi--pattern-string match "file")))
                (when file
                  (setq result
                        (list :file file
                              :family (emacs-font-ffi--pattern-string match "family")
                              :foundry (emacs-font-ffi--pattern-string match "foundry")
                              :index (let* ((key (emacs-font-ffi--cstring "index"))
                                            (out (nl-ffi-memory-allocate 4)))
                                        (unwind-protect
                                            (if (= 0 (emacs-font-ffi--fc-call
                                                      "FcPatternGetInteger" :sint32
                                                      '(:pointer :pointer :sint32 :pointer)
                                                      match (emacs-font-ffi--address key) 0
                                                      (emacs-font-ffi--address out)))
                                                (nl-ffi-libffi-u32
                                                 (emacs-font-ffi--address out) 0)
                                              0)
                                          (nl-ffi-memory-release key)
                                          (nl-ffi-memory-release out))))))))
            result)
        (when (and (integerp match) (> match 0))
          (emacs-font-ffi--fc-call "FcPatternDestroy" :void '(:pointer) match))
        (when (and (integerp pattern) (> pattern 0))
          (emacs-font-ffi--fc-call "FcPatternDestroy" :void '(:pointer) pattern))
        (when (and (integerp charset) (> charset 0))
          (emacs-font-ffi--fc-call "FcCharSetDestroy" :void '(:pointer) charset))
        (nl-ffi-memory-release result-owner)
        (nl-ffi-memory-release family-owner)
        (when foundry-owner (nl-ffi-memory-release foundry-owner))
        (nl-ffi-memory-release family-key)
        (nl-ffi-memory-release foundry-key)
        (nl-ffi-memory-release charset-key)))))

(defun emacs-font-ffi-open (path pixel-size &optional face-index)
  "Open the font file PATH at PIXEL-SIZE.
FACE-INDEX selects a face in a collection, as returned by Fontconfig.
Returns a plist (:library PTR :face PTR :size PIXEL-SIZE) on success, or nil
when the FFI is unavailable or FreeType fails (Doc 06 F1)."
  (when (and (emacs-font-ffi-available-p) (stringp path)
             (integerp pixel-size) (> pixel-size 0)
             (or (null face-index) (and (integerp face-index) (>= face-index 0))))
    (let* ((lib-owner (nl-ffi-memory-allocate 8))
           (face-owner (nl-ffi-memory-allocate 8))
           (path-owner (emacs-font-ffi--cstring path))
           (lib-address (emacs-font-ffi--address lib-owner))
           (face-address (emacs-font-ffi--address face-owner))
           (library 0) (face 0) (success nil))
      (unwind-protect
          (when (= 0 (emacs-font-ffi--call "FT_Init_FreeType" :sint32
                                           '(:pointer) lib-address))
            (setq library (ptr-read-u64 lib-address 0))
            (when (and (> library 0)
                       (= 0 (emacs-font-ffi--call
                             "FT_New_Face" :sint32
                             (list :pointer :pointer
                                   (emacs-font-ffi--c-long-ffi-type) :pointer)
                             library (emacs-font-ffi--address path-owner)
                             (or face-index 0)
                             face-address)))
              (setq face (ptr-read-u64 face-address 0))
              (when (and (> face 0)
                         (= 0 (emacs-font-ffi--call
                               "FT_Set_Pixel_Sizes" :sint32
                               '(:pointer :uint32 :uint32)
                               face 0 pixel-size)))
                (setq success t)
                (list :library library :face face :file path :size pixel-size
                      :index (or face-index 0)))))
        (unless success
          (when (> face 0)
            (emacs-font-ffi--call "FT_Done_Face" :sint32 '(:pointer) face))
          (when (> library 0)
            (emacs-font-ffi--call "FT_Done_FreeType" :sint32 '(:pointer)
                                  library)))
        (nl-ffi-memory-release lib-owner)
        (nl-ffi-memory-release face-owner)
        (nl-ffi-memory-release path-owner)))))

(defun emacs-font-ffi-char-metrics (font charcode)
  "Return CHARCODE's FreeType glyph index and pixel advance in FONT, or nil.
FONT is a plist from `emacs-font-ffi-open'."
  (when (and (emacs-font-ffi-available-p) font (integerp charcode))
    (let* ((face (plist-get font :face))
           (gi (emacs-font-ffi--call "FT_Get_Char_Index" :uint32
                                     '(:pointer :uint32) face charcode))
           (adv-owner (nl-ffi-memory-allocate (emacs-font-ffi--c-long-size)))
           (adv-address (emacs-font-ffi--address adv-owner)))
      (unwind-protect
          (when (and (> gi 0)
                     (= 0 (emacs-font-ffi--call
                           "FT_Get_Advance" :sint32
                           '(:pointer :uint32 :sint32 :pointer)
                           face gi emacs-font-ffi-FT_LOAD_DEFAULT adv-address)))
            ;; FT_Fixed is signed C long, 16.16.  On Linux LP64 this is
            ;; eight bytes; interpreting it as an unsigned 32-bit value is
            ;; incorrect even though ordinary font advances fit in 32 bits.
            (let* ((raw (if (= (emacs-font-ffi--c-long-size) 8)
                            (ptr-read-u64 adv-address 0)
                          (nl-ffi-libffi-u32 adv-address 0)))
                   (signed (if (and (= (emacs-font-ffi--c-long-size) 8)
                                    (>= raw (ash 1 63)))
                               (- raw (ash 1 64)) raw))
                   (rounded (if (< signed 0)
                                (- (ash (+ (- signed) #x8000) -16))
                              (ash (+ signed #x8000) -16))))
              (list :glyph-index gi :advance rounded)))
        (nl-ffi-memory-release adv-owner)))))

(defun emacs-font-ffi-char-advance (font charcode)
  "Return the horizontal advance of CHARCODE in FONT, in whole pixels, or nil."
  (plist-get (emacs-font-ffi-char-metrics font charcode) :advance))

(defun emacs-font-ffi-close (font)
  "Release FONT's FreeType face + library.  Returns t when it acted."
  (when (and (emacs-font-ffi-available-p) font)
    (emacs-font-ffi--call "FT_Done_Face" :sint32 '(:pointer)
                          (plist-get font :face))
    (emacs-font-ffi--call "FT_Done_FreeType" :sint32 '(:pointer)
                          (plist-get font :library))
    t))

(defun emacs-font-ffi-acquire (path pixel-size face-index)
  "Acquire a shared native font for PATH, PIXEL-SIZE and FACE-INDEX."
  (when (not noninteractive)
    (let* ((key (list path (or face-index 0) pixel-size))
           (entry (assoc key emacs-font-ffi--open-fonts)))
      (if entry
          (let ((record (cdr entry)))
            (plist-put record :references (1+ (plist-get record :references)))
            (cons key (plist-get record :native)))
        (let ((native (emacs-font-ffi-open path pixel-size face-index)))
          (when native
            (push (cons key (list :native native :references 1))
                  emacs-font-ffi--open-fonts)
            (cons key native)))))))

(defun emacs-font-ffi-release (key)
  "Release one acquired native font reference identified by KEY."
  (let ((entry (assoc key emacs-font-ffi--open-fonts)))
    (when entry
      (let* ((record (cdr entry))
             (references (1- (plist-get record :references))))
        (if (> references 0)
            (plist-put record :references references)
          (setq emacs-font-ffi--open-fonts
                (delq entry emacs-font-ffi--open-fonts))
          (emacs-font-ffi-close (plist-get record :native)))
        t))))

(defun emacs-font-ffi-realize-character (family charcode pixel-size)
  "Select FAMILY's live Fontconfig fallback for CHARCODE and realize it.
Return a provider plist containing the actual file, face and measured
advance; return nil when Fontconfig or FreeType cannot realize the glyph."
  (unless (and (stringp family) (> (length family) 0))
    (signal 'wrong-type-argument (list 'stringp family)))
  (unless (and (integerp charcode) (<= 0 charcode #x10ffff)
               (not (<= #xd800 charcode #xdfff)))
    (signal 'wrong-type-argument (list 'characterp charcode)))
  (unless (and (integerp pixel-size) (> pixel-size 0))
    (signal 'wrong-type-argument (list 'natnump pixel-size)))
  (let* ((base (emacs-font-ffi-fontconfig-match family nil ?a))
         (foundry (plist-get base :foundry))
         (match (emacs-font-ffi-fontconfig-match family foundry charcode))
         (acquired (and match
                        (emacs-font-ffi-acquire (plist-get match :file)
                                                pixel-size
                                                (plist-get match :index))))
         (native (cdr acquired))
         (metrics (and native
                       (emacs-font-ffi-char-metrics native charcode))))
    (if (and native metrics)
        (append match metrics
                (list :charcode charcode :pixel-size pixel-size
                      :native-key (car acquired)
                      :advance (plist-get metrics :advance) :native native))
      (when acquired (emacs-font-ffi-release (car acquired)))
      nil)))

(provide 'emacs-font-ffi)
;;; emacs-font-ffi.el ends here
