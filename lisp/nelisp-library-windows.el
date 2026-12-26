;;; nelisp-library-windows.el --- Win64 library output -*- lexical-binding: t; -*-

(require 'nelisp-library)
(require 'nelisp-pe-write)
(require 'nelisp-coff-archive)
(require 'nelisp-pe-resource)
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
         (object (if archive (concat (plist-get plan :name) ".obj") output))
         (unit (nelisp-library--windows-unit plan)))
    (nelisp-library--coff-object object unit)
    (when archive
      (nelisp-coff-write-file
       output
       (nelisp-coff-archive-bytes
        (list (cons object
                    (cons (with-temp-buffer
                            (set-buffer-multibyte nil)
                            (insert-file-contents-literally object)
                            (buffer-string))
                          (mapcar (lambda (export) (plist-get export :name))
                                  (plist-get plan :exports))))))))))

(defun nelisp-library--import-lib-name (output)
  "Return the import library filename for DLL OUTPUT."
  (concat output ".lib"))

(defun nelisp-library--module-definition-name (output)
  "Return the module-definition filename for DLL OUTPUT."
  (concat (file-name-sans-extension output) ".def"))

(defun nelisp-library--windows-imports (plan)
  "Return the normalized imports of PLAN with checked DLL names."
  (let ((imports (nelisp-library--imports (plist-get plan :imports))))
    (dolist (entry imports imports)
      (unless (string-match-p "\\`[A-Za-z0-9_.-]+\\'" (car entry))
        (error "Invalid imported DLL name: %S" (car entry))))))

(defun nelisp-library--windows-resources (plan output)
  "Return the resources of PLAN for the image OUTPUT.
An executable always has version information and a manifest.  A DLL has
only the resources that its specification asks for."
  (let* ((dll (eq (plist-get plan :kind) 'shared))
         (name (plist-get plan :name))
         (version (plist-get plan :version))
         (info (plist-get plan :version-info))
         (manifest (plist-get plan :manifest))
         (icon (plist-get plan :icon)))
    (append
     (when icon
       (nelisp-pe-resource-icon
        (with-temp-buffer
          (set-buffer-multibyte nil)
          (insert-file-contents-literally icon)
          (buffer-string))))
     (when (or info (not dll))
       (list (nelisp-pe-resource-version
              ;; The first value of a key counts, so INFO overrides these.
              (append info (list :version version :product name :description name
                                 :internal-name name
                                 :original-filename (file-name-nondirectory output)))
              dll)))
     (when (or manifest (not dll))
       (list (nelisp-pe-resource-manifest
              (if (stringp manifest) manifest
                (append manifest (list :name name :version version)))
              dll))))))

(defun nelisp-library-windows-executable (plan output)
  "Write the Windows program in PLAN to staged OUTPUT.
Its entry point passes the result of the :entry function to ExitProcess."
  (let* ((start 'nelisp-executable-start)
         (entry (plist-get (car (plist-get plan :exports)) :function))
         (imports (nelisp-library--windows-imports plan))
         (kernel (cl-find "kernel32.dll" imports :key (lambda (library) (downcase (car library)))
                          :test #'equal)))
    (when (cl-find start (plist-get plan :forms) :key #'cadr)
      (error "Reserved entry point name: %S" start))
    (cond ((null kernel) (setq imports (cons (list "KERNEL32.dll" "ExitProcess") imports)))
          ((not (member "ExitProcess" (cdr kernel))) (nconc kernel (list "ExitProcess"))))
    (let ((unit (nelisp-library--windows-unit
                 (append (list :forms (append (plist-get plan :forms)
                                              `((defun ,start () (extern-call ExitProcess (,entry)))))
                               :exports (list (list :name (symbol-name start) :function start
                                                    :args nil :return 'void)))
                         plan))))
      (nelisp-library--check-imports unit imports)
      (nelisp-link-units-pe32
       output (list (nelisp-link-unit-from-aot (plist-get plan :name) unit))
       (symbol-name start) imports
       (list :subsystem (plist-get plan :subsystem) :aslr t :unwind (plist-get unit :unwind)
             :resources (nelisp-library--windows-resources plan output))))))

(defun nelisp-library--windows-shared (plan output)
  "Write the DLL, import library and .def file from PLAN at staged OUTPUT."
  (let* ((imports (nelisp-library--windows-imports plan))
         (exports (mapcar (lambda (e) (plist-get e :name)) (plist-get plan :exports)))
         (unit (nelisp-library--windows-unit plan))
         (entry "$nelisp$dllmain")
         (text (plist-get unit :text))
         (dll-name (file-name-nondirectory output)))
    (nelisp-library--check-imports unit imports)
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
     imports (list :entry entry :dll-name dll-name :unwind (plist-get unit :unwind)
                   :resources (nelisp-library--windows-resources plan output)))
    (nelisp-coff-write-file (nelisp-library--module-definition-name output)
                            (nelisp-coff-module-definition dll-name exports))
    (nelisp-coff-write-file (nelisp-library--import-lib-name output)
                            (nelisp-coff-import-library-bytes dll-name exports))))

(provide 'nelisp-library-windows)

;;; nelisp-library-windows.el ends here
