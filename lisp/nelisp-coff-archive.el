;;; nelisp-coff-archive.el --- COFF import libraries -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Write short-format import libraries and .def files following the
;; Microsoft PE/COFF specification.  Output depends only on the arguments:
;; dates, owners and time stamps are zero.  MSVC link, lld-link and GNU ld
;; read these files.  `nelisp-ar-bytes' writes the archive around them.

;;; Code:

(require 'cl-lib)
(require 'nelisp-ar-write)

(defconst nelisp-coff--machine-amd64 #x8664 "IMAGE_FILE_MACHINE_AMD64.")
(defconst nelisp-coff--class-external 2 "IMAGE_SYM_CLASS_EXTERNAL.")
(defconst nelisp-coff--class-static 3 "IMAGE_SYM_CLASS_STATIC.")
(defconst nelisp-coff--class-section 104 "IMAGE_SYM_CLASS_SECTION.")
(defconst nelisp-coff--idata-flags #xC0000040
  "Section flags for initialized, readable and writable data.")
(defconst nelisp-coff--rel-addr32nb 3 "IMAGE_REL_AMD64_ADDR32NB.")

(defun nelisp-coff--string-z (string)
  "Return STRING as UTF-8 bytes with a terminating NUL."
  (concat (encode-coding-string string 'utf-8) (unibyte-string 0)))

(defun nelisp-coff--le (width values)
  "Return VALUES as concatenated little-endian integers of WIDTH bytes."
  (mapconcat (lambda (value)
               (let (bytes)
                 (dotimes (index width)
                   (push (logand (ash value (* -8 index)) 255) bytes))
                 (apply #'unibyte-string (nreverse bytes))))
             values ""))

;; ---- import library members ----

(defun nelisp-coff--idata-object (sections symbols)
  "Return an AMD64 object made of import SECTIONS and SYMBOLS.
Each section is (NAME BYTES ALIGNMENT-FLAG (OFFSET . SYMBOL-INDEX)...) with
image-relative relocations.  Each symbol is (NAME SECTION-NUMBER CLASS)."
  (let ((cursor (+ 20 (* 40 (length sections)))) (strings "") headers bodies entries)
    (dolist (section sections)
      (pcase-let* ((`(,name ,bytes ,alignment . ,relocations) section)
                   (body (concat bytes
                                 (mapconcat (lambda (relocation)
                                              (concat (nelisp-coff--le 4 (list (car relocation)
                                                                               (cdr relocation)))
                                                      (nelisp-coff--le
                                                       2 (list nelisp-coff--rel-addr32nb))))
                                            relocations ""))))
        (push (concat name (make-string (- 8 (length name)) 0)
                      (nelisp-coff--le
                       4 (list 0 0 (length bytes) cursor
                               (if relocations (+ cursor (length bytes)) 0) 0))
                      (nelisp-coff--le 2 (list (length relocations) 0))
                      (nelisp-coff--le 4 (list (logior nelisp-coff--idata-flags alignment))))
              headers)
        (push body bodies)
        (setq cursor (+ cursor (length body)))))
    (dolist (symbol symbols)
      (pcase-let ((`(,name ,section ,class) symbol))
        (push (concat (if (<= (length name) 8)
                          (concat name (make-string (- 8 (length name)) 0))
                        (prog1 (nelisp-coff--le 4 (list 0 (+ 4 (length strings))))
                          (setq strings (concat strings (nelisp-coff--string-z name)))))
                      (nelisp-coff--le 4 '(0)) (nelisp-coff--le 2 (list section 0))
                      (unibyte-string class 0))
              entries)))
    (apply #'concat
           (nelisp-coff--le 2 (list nelisp-coff--machine-amd64 (length sections)))
           (nelisp-coff--le 4 (list 0 cursor (length symbols)))
           (nelisp-coff--le 2 '(0 0))
           (append (nreverse headers) (nreverse bodies) (nreverse entries)
                   (list (nelisp-coff--le 4 (list (+ 4 (length strings)))) strings)))))

(defun nelisp-coff--short-import (dll-name symbol hint)
  "Return the short import object that takes SYMBOL from DLL-NAME by name.
HINT is the position of SYMBOL in the DLL's sorted export name table."
  (let ((data (concat (nelisp-coff--string-z symbol) (nelisp-coff--string-z dll-name))))
    (concat (nelisp-coff--le 2 (list 0 #xffff 0 nelisp-coff--machine-amd64))
            (nelisp-coff--le 4 (list 0 (length data)))
            ;; Type: IMPORT_CODE (0), name type IMPORT_NAME (1) in bits 2-4.
            (nelisp-coff--le 2 (list hint 4))
            data)))

(defun nelisp-coff-import-library-bytes (dll-name exports)
  "Return an import library for the functions EXPORTS of DLL-NAME."
  (unless (and exports (<= (length exports) #xfffc)) (error "Invalid DLL export count"))
  (let* ((stem (file-name-sans-extension dll-name))
         (descriptor (concat "__IMPORT_DESCRIPTOR_" stem))
         (null-descriptor "__NULL_IMPORT_DESCRIPTOR")
         (null-thunk (concat "\177" stem "_NULL_THUNK_DATA"))
         (external nelisp-coff--class-external)
         (static nelisp-coff--class-static)
         (section nelisp-coff--class-section)
         (name-bytes (nelisp-coff--string-z dll-name))
         (hints (make-hash-table :test 'equal))
         (hint 0))
    (dolist (name (sort (copy-sequence exports) #'string<))
      (when (gethash name hints) (error "Duplicate DLL export: %s" name))
      (puthash name hint hints)
      (setq hint (1+ hint)))
    (nelisp-ar-bytes
     (append
      (list
       ;; The descriptor: lookup table, DLL name and address table RVAs.
       ;; The section flags ask for 2, 4 or 8 byte alignment.
       (list dll-name
             (nelisp-coff--idata-object
              (list (list ".idata$2" (make-string 20 0) #x00300000
                          '(12 . 2) '(0 . 3) '(16 . 4))
                    (list ".idata$6" (concat name-bytes (if (zerop (% (length name-bytes) 2)) "" "\0"))
                          #x00200000))  ; IMAGE_SCN_ALIGN_2BYTES
              (list (list descriptor 1 external) (list ".idata$2" 1 section)
                    (list ".idata$6" 2 static) (list ".idata$4" 0 section)
                    (list ".idata$5" 0 section) (list null-descriptor 0 external)
                    (list null-thunk 0 external)))
             (list descriptor))
       (list dll-name
             (nelisp-coff--idata-object
              (list (list ".idata$3" (make-string 20 0) #x00300000))
              (list (list null-descriptor 1 external)))
             (list null-descriptor))
       (list dll-name
             (nelisp-coff--idata-object
              (list (list ".idata$5" (make-string 8 0) #x00400000)
                    (list ".idata$4" (make-string 8 0) #x00400000))
              (list (list null-thunk 1 external)))
             (list null-thunk)))
      (mapcar (lambda (name)
                (list dll-name (nelisp-coff--short-import dll-name name (gethash name hints))
                      (list (concat "__imp_" name) name)))
              exports))
     t)))

(defun nelisp-coff-module-definition (dll-name exports)
  "Return the text of a module-definition file for EXPORTS of DLL-NAME."
  (concat "LIBRARY \"" dll-name "\"\nEXPORTS\n"
          (mapconcat (lambda (name) (concat "    \"" name "\"\n")) exports "")))

(defun nelisp-coff-write-file (path bytes)
  "Write the unibyte string BYTES to PATH and return PATH."
  (let ((coding-system-for-write 'no-conversion))
    (write-region bytes nil path nil 'silent))
  path)

(provide 'nelisp-coff-archive)
;;; nelisp-coff-archive.el ends here
