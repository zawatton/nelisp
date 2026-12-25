;;; nelisp-value-layout.el --- Dormant Doc 252 code generation -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; WORD classes, physical compatibility slots and object kinds are separate
;; namespaces.  Selecting the scratch profile only changes generated forms;
;; it does not change the published value-layout or artifact ABI version.
;; A switched runtime is NOT supported until sentinel migration and the GC
;; walkers are complete.  The standalone build refuses that configuration.

;;; Code:

(require 'cl-lib)

(defconst nelisp-value-layout--profiles
  '((v1 :nil 3 :t 7 :fixnum-mask 3 :fixnum-tag 1 :fixnum-shift 2
        :view 0 :cons 2 :string 4 :vectorlike 6 :symbol 6 :float 0
        :exit 0 :decline 2)
    (doc252 :nil 0 :t 48 :fixnum-mask 3 :fixnum-tag 2 :fixnum-shift 2
            :view nil :cons 3 :string 4 :vectorlike 5 :symbol 0 :float 7
            :exit 1 :decline 9))
  "Emit-time WORD profiles.  A physical slot is never a WORD class.
The two Doc 252 non-value results have reserved low bits 001.  The v1
sentinels describe the existing mixed-result ABI, not a completed step 0.")

(defconst nelisp-value-layout-object-kinds
  '((nil . 0) (t . 1) (int . 2) (float . 3) (symbol . 4)
    (str . 5) (mut-str . 6) (cons . 7) (vector . 8) (char-table . 9)
    (bool-vector . 10) (cell . 11) (record . 12) (bignum . 13)
    (unibyte-str . 14) (unibyte-mut-str . 15) (uninterned-symbol . 16)
    (byte-code-function . 17) (native-subr . 18) (symbol-with-pos . 19)
    (sub-char-table . 24))
  "Semantic object kinds, also used in physical compatibility slot headers.
These numbers do not change when a WORD class changes.")

(defvar nelisp-value-layout-profile
  (let ((switch (getenv "NELISP_VALUE_LAYOUT_SCRATCH")))
    (cond ((or (null switch) (equal switch "")) 'v1)
          ((equal switch "doc252") 'doc252)
          (t (error "Unknown NELISP_VALUE_LAYOUT_SCRATCH: %s" switch))))
  "Build-time selection, default v1.  doc252 is for isolated generators only.
Bind this before generating source, not after a source constant was loaded.")

(defun nelisp-value-layout-constant (key)
  "Return the selected WORD profile's KEY, including a deliberately nil view."
  (let ((profile (assq nelisp-value-layout-profile nelisp-value-layout--profiles)))
    (unless (and profile (plist-member (cdr profile) key))
      (error "Unknown value layout parameter: %S/%S" nelisp-value-layout-profile key))
    (plist-get (cdr profile) key)))

(defun nelisp-value-layout-kind (kind)
  "Return semantic object KIND, independent of the selected WORD profile."
  (let ((entry (assq kind nelisp-value-layout-object-kinds)))
    (unless entry (error "Unknown object kind: %S" kind))
    (cdr entry)))

(defun nelisp-value-layout-word-test (class word)
  "Emit a pure test of WORD's CLASS.  WORD must be a side-effect-free operand."
  (pcase class
    ((or :nil :t) `(= ,word ,(nelisp-value-layout-constant class)))
    (:fixnum `(= (logand ,word ,(nelisp-value-layout-constant :fixnum-mask))
                 ,(nelisp-value-layout-constant :fixnum-tag)))
    (:view (let ((tag (nelisp-value-layout-constant :view)))
             (if tag `(= (logand ,word 7) ,tag) 0)))
    ((or :cons :string :vectorlike :symbol :float)
     `(= (logand ,word 7) ,(nelisp-value-layout-constant class)))
    (_ (error "Unknown WORD class: %S" class))))

(defun nelisp-value-layout-word-address (class word)
  "Emit the untagged address of WORD of already validated CLASS.
Symbol displacements in Doc 252 require a symbol base and are deliberately
excluded: they belong to the later walker/symbol-restoration step."
  (when (and (eq class :symbol) (eq nelisp-value-layout-profile 'doc252))
    (error "Doc 252 symbol addresses require the step B symbol base"))
  `(- ,word ,(nelisp-value-layout-constant class)))

(defun nelisp-value-layout-reference-word (class address)
  "Emit a reference WORD of CLASS from aligned ADDRESS."
  (when (and (eq class :symbol) (eq nelisp-value-layout-profile 'doc252))
    (error "Doc 252 symbol offsets require the step B symbol base"))
  `(+ ,address ,(nelisp-value-layout-constant class)))

(defun nelisp-value-layout-fixnum (number)
  "Emit the WORD of already range-checked NUMBER."
  `(+ (* ,number ,(ash 1 (nelisp-value-layout-constant :fixnum-shift)))
      ,(nelisp-value-layout-constant :fixnum-tag)))

(defun nelisp-value-layout-slot-tag (slot &optional full-word)
  "Emit a physical compatibility SLOT header load, never a WORD decode."
  `(,(if full-word 'heap-read-u64 'heap-read-u8) ,slot 0))

(defun nelisp-value-layout-slot-store-tag (slot kind)
  "Emit a physical SLOT tag store of semantic KIND, never a WORD store."
  `(ptr-write-u64 ,slot 0 ,(nelisp-value-layout-kind kind)))

(defun nelisp-value-layout-slot-inline-string-test (tag)
  "Emit the physical inline-string TAG test, excluding mutable string boxes."
  `(if (= ,tag ,(nelisp-value-layout-kind 'str)) 1
     (= ,tag ,(nelisp-value-layout-kind 'unibyte-str))))

(defun nelisp-value-layout-word-inline-string-test (word tag)
  "Emit the legacy inline-string WORD test using a caller's scratch TAG."
  (if (nelisp-value-layout-constant :view)
      `(if ,(nelisp-value-layout-word-test :view word)
           (let* ((,tag ,(nelisp-value-layout-slot-tag word)))
             ,(nelisp-value-layout-slot-inline-string-test tag))
         0)
    0))

(defun nelisp-value-layout-load-view (word scratch)
  "Emit WORD -> physical view; an aligned WORD is a view only in v1."
  (if (nelisp-value-layout-constant :view)
      `(if ,(nelisp-value-layout-word-test :view word) ,word
         (extern-call nl_sexp_clone_into ,word ,scratch))
    `(extern-call nl_sexp_clone_into ,word ,scratch)))

(defun nelisp-value-layout-cons-load (word cdrp &optional physical)
  "Emit a load of a validated direct cons WORD, or its physical backing.
The caller owns type validation and nil/error handling."
  `(,(if physical 'heap-read-u64 'ptr-read-u64)
    ,(nelisp-value-layout-word-address :cons word) ,(if cdrp 8 0)))

(defun nelisp-value-layout-word-kind (word)
  "Emit the semantic kind of a validated WORD, distinct from its low bits."
  (if (eq nelisp-value-layout-profile 'v1)
      ;; Keep the v1 expression's branch order and instruction shape.
      `(if ,(nelisp-value-layout-word-test :view word)
           ,(nelisp-value-layout-slot-tag word)
         (if (= (logand ,word 1) 1)
             (if ,(nelisp-value-layout-word-test :fixnum word) ,(nelisp-value-layout-kind 'int)
               (if ,(nelisp-value-layout-word-test :nil word)
                   ,(nelisp-value-layout-kind 'nil) ,(nelisp-value-layout-kind 't)))
           (if ,(nelisp-value-layout-word-test :vectorlike word)
               (logand (heap-read-u8 ,(nelisp-value-layout-word-address :vectorlike word) 0) 63)
             (if ,(nelisp-value-layout-word-test :cons word) ,(nelisp-value-layout-kind 'cons)
               (if (< (heap-read-u64 ,(nelisp-value-layout-word-address :string word) 8) 0)
                   ,(nelisp-value-layout-kind 'unibyte-str) ,(nelisp-value-layout-kind 'str))))))
    `(if ,(nelisp-value-layout-word-test :fixnum word) ,(nelisp-value-layout-kind 'int)
       (if ,(nelisp-value-layout-word-test :nil word) ,(nelisp-value-layout-kind 'nil)
         (if ,(nelisp-value-layout-word-test :t word) ,(nelisp-value-layout-kind 't)
           (if ,(nelisp-value-layout-word-test :symbol word) ,(nelisp-value-layout-kind 'symbol)
             (if ,(nelisp-value-layout-word-test :cons word) ,(nelisp-value-layout-kind 'cons)
               (if ,(nelisp-value-layout-word-test :string word)
                   (if (< (heap-read-u64 ,(nelisp-value-layout-word-address :string word) 8) 0)
                       ,(nelisp-value-layout-kind 'unibyte-str) ,(nelisp-value-layout-kind 'str))
                 (if ,(nelisp-value-layout-word-test :vectorlike word)
                     (logand (heap-read-u8 ,(nelisp-value-layout-word-address :vectorlike word) 0) 63)
                   ,(nelisp-value-layout-kind 'float))))))))))

(defun nelisp-value-layout-require-runtime-v1 ()
  "Refuse a switched runtime until the status and collector migrations land."
  (unless (eq nelisp-value-layout-profile 'v1)
    (error "Doc 252 scratch runtime needs step 0 and step B; generators only")))

(provide 'nelisp-value-layout)
;;; nelisp-value-layout.el ends here
