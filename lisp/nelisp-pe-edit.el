;;; nelisp-pe-edit.el --- Add a resource section to a PE image -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; The Windows runtime is linked once.  A program made from it needs its own
;; icon, version, manifest and subsystem, so this library changes the headers
;; of a finished PE32+ image and places a .rsrc section behind the others.
;; It works on the header bytes alone; the caller copies the section bytes.

;;; Code:

(require 'cl-lib)
(require 'nelisp-pe-resource)

(defconst nelisp-pe-edit--section-header-size 40 "Size of IMAGE_SECTION_HEADER.")
(defconst nelisp-pe-edit--optional-header-size 240
  "Size of IMAGE_OPTIONAL_HEADER64 with sixteen data directories.")
(defconst nelisp-pe-edit--rsrc-flags #x40000040
  "IMAGE_SCN_CNT_INITIALIZED_DATA and IMAGE_SCN_MEM_READ.")

(defun nelisp-pe-edit--get (bytes offset width)
  "Return the little-endian integer of WIDTH bytes at OFFSET in BYTES."
  (let ((value 0))
    (dotimes (index width)
      (setq value (logior value (ash (aref bytes (+ offset index)) (* 8 index)))))
    value))

(defun nelisp-pe-edit--put (bytes offset width value)
  "Store VALUE as a little-endian integer of WIDTH bytes at OFFSET in BYTES."
  (unless (<= 0 value (1- (ash 1 (* 8 width)))) (error "PE field out of range: %S" value))
  (dotimes (index width)
    (aset bytes (+ offset index) (logand (ash value (* -8 index)) 255))))

(defun nelisp-pe-edit--align (value alignment)
  "Round VALUE up to a multiple of ALIGNMENT."
  (* alignment (/ (+ value alignment -1) alignment)))

(defun nelisp-pe-edit-add-resources (header file-size resources subsystem)
  "Return the parts of a PE image with RESOURCES added, as a list.
HEADER is the first 4096 bytes of the image and FILE-SIZE its size.
RESOURCES is a list for `nelisp-pe-resource-section' and SUBSYSTEM is
`console', `gui' or nil, which changes nothing.  The value is (NEW-HEADER
COPY-FROM SECTION): the new file is NEW-HEADER, the old bytes from COPY-FROM
to the end, zeros up to a multiple of 512, and SECTION."
  (unless (and (= (length header) 4096) (equal (substring header 0 2) "MZ"))
    (error "Not a PE image"))
  (let* ((pe (nelisp-pe-edit--get header 60 4))
         (optional (+ pe 24)) (table (+ optional nelisp-pe-edit--optional-header-size)))
    (unless (and (< table 4096) (equal (substring header pe (+ pe 4)) "PE\0\0")
                 (= (nelisp-pe-edit--get header (+ pe 4) 2) #x8664)
                 (= (nelisp-pe-edit--get header (+ pe 20) 2) nelisp-pe-edit--optional-header-size)
                 (= (nelisp-pe-edit--get header optional 2) #x20b))
      (error "Not an x86-64 PE image"))
    (let* ((count (nelisp-pe-edit--get header (+ pe 6) 2))
           (section-alignment (nelisp-pe-edit--get header (+ optional 32) 4))
           (file-alignment (nelisp-pe-edit--get header (+ optional 36) 4))
           (old-size (nelisp-pe-edit--get header (+ optional 60) 4))
           (end (+ table (* nelisp-pe-edit--section-header-size count)))
           (new-end (+ end nelisp-pe-edit--section-header-size))
           ;; A full header grows by whole file units, and with it every
           ;; section moves in the file.  Its addresses stay.
           (new-size (max old-size (nelisp-pe-edit--align new-end file-alignment)))
           (shift (- new-size old-size))
           (rva (nelisp-pe-edit--get header (+ optional 56) 4))
           (raw (nelisp-pe-edit--align (+ file-size shift) file-alignment))
           (section (nelisp-pe-resource-section resources rva))
           (padded (nelisp-pe-edit--align (length section) file-alignment))
           (bytes (concat (substring header 0 end) (make-string (- new-size end) 0))))
      (unless (and (= file-alignment 512) (<= new-size 4096)
                   (zerop (% rva section-alignment)))
        (error "Unsupported PE section layout"))
      (unless (zerop (nelisp-pe-edit--get header (+ optional 112 16) 4))
        (error "The PE image already has resources"))
      (dotimes (index count)
        (let* ((entry (+ table (* nelisp-pe-edit--section-header-size index)))
               (pointer (nelisp-pe-edit--get header (+ entry 20) 4)))
          (when (> pointer 0) (nelisp-pe-edit--put bytes (+ entry 20) 4 (+ pointer shift)))))
      (dotimes (index 5) (aset bytes (+ end index) (aref ".rsrc" index)))
      (nelisp-pe-edit--put bytes (+ end 8) 4 (length section))
      (nelisp-pe-edit--put bytes (+ end 12) 4 rva)
      (nelisp-pe-edit--put bytes (+ end 16) 4 padded)
      (nelisp-pe-edit--put bytes (+ end 20) 4 raw)
      (nelisp-pe-edit--put bytes (+ end 36) 4 nelisp-pe-edit--rsrc-flags)
      (nelisp-pe-edit--put bytes (+ pe 6) 2 (1+ count))
      (nelisp-pe-edit--put bytes (+ optional 8) 4
                           (+ (nelisp-pe-edit--get header (+ optional 8) 4) padded))
      (nelisp-pe-edit--put bytes (+ optional 56) 4
                           (nelisp-pe-edit--align (+ rva (length section)) section-alignment))
      (nelisp-pe-edit--put bytes (+ optional 60) 4 new-size)
      ;; The check sum is optional for programs; an old one would be wrong.
      (nelisp-pe-edit--put bytes (+ optional 64) 4 0)
      (when subsystem
        (nelisp-pe-edit--put bytes (+ optional 68) 2
                             (pcase subsystem ('gui 2) ('console 3)
                                    (_ (error "Invalid subsystem: %S" subsystem)))))
      (nelisp-pe-edit--put bytes (+ optional 112 16) 4 rva)
      (nelisp-pe-edit--put bytes (+ optional 112 20) 4 (length section))
      (list bytes old-size
            (concat section (make-string (- padded (length section)) 0))))))

(provide 'nelisp-pe-edit)
;;; nelisp-pe-edit.el ends here
