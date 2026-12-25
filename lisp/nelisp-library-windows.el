;;; nelisp-library-windows.el --- Win64 library output -*- lexical-binding: t; -*-

(require 'nelisp-library)
(require 'nelisp-pe-write)
(require 'nelisp-static-linker)

(defun nelisp-library--unwind-info (frame allocation-end saves prologue-end)
  "Encode the AMD64 UNWIND_INFO for the compiler's Win64 frame."
  (unless (and (<= prologue-end 255) (<= (/ frame 8) #xffff))
    (error "Win64 prologue is too large for unwind records"))
  ;; The unwinder processes slots in descending instruction-offset order.
  ;; R15 (frame offset zero) anchors stack-relative saves across calls.
  (let ((codes (concat
                (unibyte-string prologue-end #x03) ; UWOP_SET_FPREG
                (apply #'concat
                       (mapcar (lambda (save)
                                 (pcase-let ((`(,register ,offset ,end) save))
                                   (unibyte-string end (logior (ash register 4) #x04)
                                                   (/ offset 8) 0))) ; UWOP_SAVE_NONVOL
                               saves))
                (if (<= frame 128)
                    (unibyte-string allocation-end (logior (ash (1- (/ frame 8)) 4) #x02))
                  (unibyte-string allocation-end #x01 (logand (/ frame 8) #xff)
                                  (ash (/ frame 8) -8))) ; UWOP_ALLOC_SMALL/LARGE
                (unibyte-string 1 #x50)))) ; UWOP_PUSH_NONVOL rbp at offset 1
    (concat (unibyte-string 1 prologue-end (/ (length codes) 2) 15)
            codes (if (zerop (% (length codes) 4)) "" (unibyte-string 0 0)))))

(defun nelisp-library--windows-unit (plan)
  "Compile PLAN for Win64 and attach unwind records for its functions."
  (let* ((records (make-hash-table :test 'equal))
         (nelisp-aot-compiler-win64-unwind-function
          (lambda (name frame allocation-end saves prologue-end)
            (puthash (symbol-name name)
                     (nelisp-library--unwind-info frame allocation-end saves prologue-end)
                     records)))
         (unit (nelisp-library--compile (plist-get plan :forms)
                                        (plist-get plan :exports) 'coff)))
    (plist-put
     unit :unwind
     (mapcar (lambda (function)
               (let* ((name (plist-get function :name))
                      (start (plist-get function :offset))
                      (size (plist-get function :size))
                      (info (gethash name records)))
                 (unless info (error "Missing Win64 unwind information for %s" name))
                 (list start (+ start size) info)))
             (plist-get unit :defuns)))))

(defun nelisp-library--coff-object (path unit)
  "Write a COFF object at PATH using the explicit AOT addends in UNIT."
  (dolist (key '(:text :data))
    (plist-put unit key (copy-sequence (plist-get unit key))))
  (dolist (reloc (plist-get unit :relocs))
    (let* ((type (plist-get reloc :type))
           (section (or (plist-get reloc :section) 'text))
           (offset (plist-get reloc :offset))
           (addend (+ (or (plist-get reloc :addend) 0) (if (memq type '(pc32 plt32)) 4 0)))
           (bytes (plist-get unit (if (eq section 'data) :data :text))))
      (dotimes (index (if (eq type 'abs64) 8 4))
        (aset bytes (+ offset index) (logand (ash addend (* -8 index)) #xff)))))
  (nelisp-pe-write-binary path unit))

(defun nelisp-library--windows-relocatable (plan output)
  "Write the Win64 object or static archive in PLAN to staged OUTPUT."
  (let* ((archive (eq (plist-get plan :kind) 'static))
         (object (if archive (concat (plist-get plan :name) ".obj") output)))
    (nelisp-library--coff-object object (nelisp-library--windows-unit plan))
    (when archive (nelisp-library--run "ar" "rcsD" output object))))

(defun nelisp-library--import-lib-name (output)
  "Return the MinGW import archive filename for DLL OUTPUT."
  (concat output ".lib"))

(defun nelisp-library--windows-shared (plan output)
  "Write the DLL and its MinGW import library from PLAN at staged OUTPUT."
  (let* ((imports (nelisp-library--imports (plist-get plan :imports)))
         (exports (mapcar (lambda (e) (plist-get e :name)) (plist-get plan :exports)))
         (unit (nelisp-library--windows-unit plan))
         (entry "$nelisp$dllmain")
         (text (plist-get unit :text))
         (dll-name (file-name-nondirectory output)))
    (nelisp-library--check-imports unit imports)
    (dolist (entry imports)
      (unless (string-match-p "\\`[A-Za-z0-9_.-]+\\'" (car entry))
        (error "Invalid imported DLL name: %S" (car entry))))
    (when (cl-find entry (plist-get unit :symbols) :test #'equal
                   :key (lambda (symbol) (plist-get symbol :name)))
      (error "Reserved DLL entry symbol: %s" entry))
    ;; Include the existing leaf DllMain stub in the linked text layout.
    ;; This accounts for its bytes before assigning any section RVAs.
    (plist-put unit :text (concat text nelisp-pe--default-dllmain-stub))
    (plist-put unit :symbols
               (cons (nelisp-link-symbol entry (length text) :section 'text :type 'func)
                     (plist-get unit :symbols)))
    (nelisp-link-units-pe32-dll
     output (list (nelisp-link-unit-from-aot (plist-get plan :name) unit)) exports
     imports (list :entry entry :dll-name dll-name :unwind (plist-get unit :unwind)))
    (with-temp-file "exports.def"
      (insert "EXPORTS\n")
      (dolist (name exports) (insert "  \"" name "\"\n")))
    (let ((dlltool (or (executable-find "x86_64-w64-mingw32-dlltool")
                       (executable-find "dlltool")
                       (error "MinGW dlltool is required for the Windows import library"))))
      (nelisp-library--run dlltool "-m" "i386:x86-64"
                           "-D" dll-name "-d" "exports.def"
                           "-l" (nelisp-library--import-lib-name output)))))

(provide 'nelisp-library-windows)

;;; nelisp-library-windows.el ends here
