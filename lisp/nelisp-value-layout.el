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
        :view 0 :cons 2 :string 4 :vectorlike 6 :symbol 6 :float 6
        :exit 0 :decline 2 :runtime t :immediate-bit t)
    ;; Trials of the shared accessors.  `swap' exchanges the classes Doc 252
    ;; changes, cons and vectorlike, inside the three aligned classes that are
    ;; possible while views are WORDs: a place that still spells the v1 tag
    ;; reads a wrong object.  `swap-wide' also drops the property that bit 0
    ;; tells an immediate, which Doc 252 does not keep.
    (swap :nil 3 :t 7 :fixnum-mask 3 :fixnum-tag 1 :fixnum-shift 2
          :view 0 :cons 6 :string 4 :vectorlike 2 :symbol 2 :float 2
          :exit 0 :decline 2 :runtime t :immediate-bit t :null-guard vectorlike)
    ;; `swap' puts vectorlike on 2, which is also the raw decline result: its
    ;; test must not match an address below 8 (`:null-guard').  `swap-sv'
    ;; exchanges string and vectorlike, keeps cons at 2 and needs no guard.
    (swap-sv :nil 3 :t 7 :fixnum-mask 3 :fixnum-tag 1 :fixnum-shift 2
             :view 0 :cons 2 :string 6 :vectorlike 4 :symbol 4 :float 4
             :exit 0 :decline 2 :runtime t :immediate-bit t)
    ;; Keep the heap classes fixed while exchanging nil and t.
    (swap-nt :nil 7 :t 3 :fixnum-mask 3 :fixnum-tag 1 :fixnum-shift 2
             :view 0 :cons 2 :string 4 :vectorlike 6 :symbol 6 :float 6
             :exit 0 :decline 2 :runtime t :immediate-bit t)
    ;; Reserved immediate-shaped results outside the v1 value encodings.
    (status :nil 3 :t 7 :fixnum-mask 3 :fixnum-tag 1 :fixnum-shift 2
            :view 0 :cons 2 :string 4 :vectorlike 6 :symbol 6 :float 6
            :exit 11 :decline 15 :runtime t :immediate-bit t)
    ;; Keep heap classes and literals fixed; increase the fixnum payload shift.
    (fx3 :nil 3 :t 7 :fixnum-mask 7 :fixnum-tag 1 :fixnum-shift 3
         :view 0 :cons 2 :string 4 :vectorlike 6 :symbol 6 :float 6
         :exit 0 :decline 2 :runtime t :immediate-bit t)
    (swap-wide :nil 3 :t 7 :fixnum-mask 3 :fixnum-tag 1 :fixnum-shift 2
               :view 0 :cons 6 :string 4 :vectorlike 2 :symbol 2 :float 2
               :exit 0 :decline 2 :runtime t :immediate-bit nil :null-guard vectorlike)
    ;; Absolute tags for the symbol/float separation trial. Exact immediate
    ;; classification permits the two aligned classes to reuse low bits 3/7.
    (split-absolute :nil 3 :t 7 :fixnum-mask 3 :fixnum-tag 1 :fixnum-shift 2
                    :view 0 :cons 2 :string 4 :vectorlike 6 :symbol 3 :float 7
                    :exit 0 :decline 2 :runtime t :immediate-bit nil
                    :null-guard (symbol float))
    (doc252 :nil 0 :t 48 :fixnum-mask 3 :fixnum-tag 2 :fixnum-shift 2
            :view nil :cons 3 :string 4 :vectorlike 5 :symbol 0 :float 7
            :exit 1 :decline 9 :runtime nil :immediate-bit nil))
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
          ((member switch '("swap" "swap-sv" "swap-nt" "status" "swap-wide" "fx3" "split-absolute" "doc252")) (intern switch))
          (t (error "Unknown NELISP_VALUE_LAYOUT_SCRATCH: %s" switch))))
  "Build-time selection, default v1.  doc252 is for isolated generators only;
swap and swap-wide build a complete runtime for measurements.
Bind this before generating source, not after a source constant was loaded.")

(defun nelisp-value-layout-image-number ()
  "Return the stable image header number for the selected WORD layout."
  (pcase nelisp-value-layout-profile
    ('v1 1) ('swap 2) ('swap-sv 3) ('swap-nt 4)
    ('status 5) ('fx3 6) ('swap-wide 7) ('doc252 8) ('split-absolute 9)
    (_ (error "No image layout number for %S" nelisp-value-layout-profile))))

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

(defun nelisp-value-layout--split-object-classes-p ()
  "Whether the trial separates absolute symbol and float tags."
  (eq nelisp-value-layout-profile 'split-absolute))

(defun nelisp-value-layout-word-test (class word)
  "Emit a pure test of WORD's CLASS.  WORD must be a side-effect-free operand."
  (pcase class
    ((or :nil :t) `(= ,word ,(nelisp-value-layout-constant class)))
    (:fixnum `(= (logand ,word ,(nelisp-value-layout-constant :fixnum-mask))
                 ,(nelisp-value-layout-constant :fixnum-tag)))
    (:view (let ((tag (nelisp-value-layout-constant :view)))
             (if tag `(= (logand ,word 7) ,tag) 0)))
    ((or :cons :string :vectorlike :symbol :float)
     (let ((test `(= (logand ,word 7) ,(nelisp-value-layout-constant class))))
       (if (nelisp-value-layout--split-object-classes-p)
           (pcase class
             (:vectorlike `(if ,test 1
                            (if (= (logand ,word 3) 3)
                              (if (< ,word 8) 0 1) 0)))
             ((or :symbol :float) `(if ,test (if (< ,word 8) 0 1) 0))
             (_ test))
         test)))
    (_ (error "Unknown WORD class: %S" class))))

(defun nelisp-value-layout-word-address (class word)
  "Emit the untagged address of WORD of already validated CLASS.
Symbol displacements in Doc 252 require a symbol base and are deliberately
excluded: they belong to the later walker/symbol-restoration step."
  (when (and (eq class :symbol) (eq nelisp-value-layout-profile 'doc252))
    (error "Doc 252 symbol addresses require the step B symbol base"))
  (if (and (nelisp-value-layout--split-object-classes-p) (eq class :vectorlike))
      `(logand ,word -8)
    `(- ,word ,(nelisp-value-layout-constant class))))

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

(defun nelisp-value-layout--split-word-kind (word)
  "Classify a validated split WORD with class-specific header displacements."
  (let ((bits (make-symbol "kind-bits")))
    `(let* ((,bits (logand ,word 7)))
       (if (= ,bits ,(nelisp-value-layout-constant :view))
           ,(nelisp-value-layout-slot-tag word)
         (if (= (logand ,bits ,(nelisp-value-layout-constant :fixnum-mask))
                ,(nelisp-value-layout-constant :fixnum-tag))
             ,(nelisp-value-layout-kind 'int)
           (if (= ,bits ,(nelisp-value-layout-constant :cons))
               ,(nelisp-value-layout-kind 'cons)
             (if (= ,bits ,(nelisp-value-layout-constant :vectorlike))
                 (logand (heap-read-u8 (- ,word ,(nelisp-value-layout-constant :vectorlike)) 0) 63)
               (if (= ,bits ,(nelisp-value-layout-constant :symbol))
                   (if (= ,word ,(nelisp-value-layout-constant :nil))
                       ,(nelisp-value-layout-kind 'nil)
                     (logand (heap-read-u8 ,(nelisp-value-layout-word-address :symbol word) 0) 63))
                 (if (= ,bits ,(nelisp-value-layout-constant :float))
                     (if (= ,word ,(nelisp-value-layout-constant :t))
                         ,(nelisp-value-layout-kind 't)
                       (logand (heap-read-u8 ,(nelisp-value-layout-word-address :float word) 0) 63))
                   (if (< (heap-read-u64 ,(nelisp-value-layout-word-address :string word) 8) 0)
                       ,(nelisp-value-layout-kind 'unibyte-str)
                     ,(nelisp-value-layout-kind 'str)))))))))))

(defun nelisp-value-layout--known-string-data (word)
  "Read the data field of a validated String WORD or legacy string view."
  (let ((w (if (symbolp word) word (make-symbol "string-word"))))
    (let ((form `(if ,(nelisp-value-layout-word-test :string w)
                     (ptr-read-u64 ,(nelisp-value-layout-word-address :string w) 24)
                   (ptr-read-u64 ,w 16))))
      (if (eq w word) form `(let* ((,w ,word)) ,form)))))

(defun nelisp-value-layout-word-kind (word)
  "Emit the semantic kind of a validated WORD, distinct from its low bits."
  (if (nelisp-value-layout--split-object-classes-p)
      (nelisp-value-layout--split-word-kind word)
    (if (nelisp-value-layout-constant :view)
      ;; Keep the v1 expression's branch order and instruction shape.
      `(if ,(nelisp-value-layout-word-test :view word)
           ,(nelisp-value-layout-slot-tag word)
         (if ,(nelisp-value-layout--test '= 'immediate word)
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
                   ,(nelisp-value-layout-kind 'float)))))))))))

;;;; Value-word forms

;; Native sources spell the WORD layout with these forms and nothing else.
;; `nelisp-value-layout-lower' replaces them where a unit enters the compiler,
;; so the published encoding is written once, in `nelisp-value-layout--profiles'
;; and here.  tools/value-layout/word-forms.py finds and refuses direct uses.

(defconst nelisp-value-layout-slot-bytes 32
  "Bytes of a physical compatibility slot (a view, an OUT slot, a box).")

(defun nelisp-value-layout--class-key (class)
  "Return the profile key of the symbol CLASS."
  (or (cdr (assq class '((view . :view) (cons . :cons) (string . :string)
                         (vectorlike . :vectorlike) (vectorlike-only . :vectorlike)
                         (symbol . :symbol) (float . :float)
                         (fixnum . :fixnum))))
      (error "Unknown value-word class: %S" class)))

(defun nelisp-value-layout--test (operator class word)
  "Emit OPERATOR, `=' or `/=', on the class bits of WORD for CLASS."
  (pcase class
    ;; An immediate is a fixnum, nil or t; every other WORD is an address.
    ;; The bitmap shortcut uses vectorlike-tagged bounds. In split layouts
    ;; symbols and floats take the common class-aware marker instead.
    ('vectorlike-only
     (if (nelisp-value-layout--split-object-classes-p)
         `(,operator (logand ,word 7) ,(nelisp-value-layout-constant :vectorlike))
       (nelisp-value-layout--test operator 'vectorlike word)))
    ((and (or 'immediate 'heap)
          (guard (not (nelisp-value-layout-constant :immediate-bit))))
     (let* ((w (if (symbolp word) word (make-symbol "word")))
            (yes (if (eq (eq operator '=) (eq class 'immediate)) 1 0))
            (test `(if ,(nelisp-value-layout--test '= 'fixnum w) ,yes
                     (if ,(nelisp-value-layout--test '= 'nil w) ,yes
                       (if ,(nelisp-value-layout--test '= 't w) ,yes ,(- 1 yes))))))
       (if (eq w word) test `(let* ((,w ,word)) ,test))))
    ;; A legacy view or a direct cons passes through the pointer ABI.
    ;; In v1 these two classes differ in one bit, so preserve its mask test.
    ((and 'vectorlike (guard (nelisp-value-layout--split-object-classes-p)))
     (let* ((w (if (symbolp word) word (make-symbol "word")))
            (test (nelisp-value-layout-word-test :vectorlike w))
            (test (if (eq operator '=) test `(if ,test 0 1))))
       (if (eq w word) test `(let* ((,w ,word)) ,test))))
    ((and 'cons-or-vectorlike (guard (nelisp-value-layout--split-object-classes-p)))
     (let* ((w (if (symbolp word) word (make-symbol "word")))
            (test `(if ,(nelisp-value-layout--test '= 'cons w)
                       ,(if (eq operator '=) 1 0)
                     ,(nelisp-value-layout--test operator 'vectorlike w))))
       (if (eq w word) test `(let* ((,w ,word)) ,test))))
    ((or 'view-or-cons 'cons-or-vectorlike)
     (let* ((first-class (if (eq class 'view-or-cons) 'view 'cons))
            (second-class (if (eq class 'view-or-cons) 'cons 'vectorlike))
            (first-tag (nelisp-value-layout-constant (nelisp-value-layout--class-key first-class)))
            (second-tag (nelisp-value-layout-constant (nelisp-value-layout--class-key second-class)))
            (difference (logxor first-tag second-tag)))
       (if (= (logand difference (1- difference)) 0)
           (let ((mask (logxor 7 difference)))
             `(,operator (logand ,word ,mask) ,(logand first-tag mask)))
         (let* ((w (if (symbolp word) word (make-symbol "word")))
                (test `(if ,(nelisp-value-layout--test '= first-class w)
                           ,(if (eq operator '=) 1 0)
                         ,(nelisp-value-layout--test operator second-class w))))
           (if (eq w word) test `(let* ((,w ,word)) ,test))))))
    ('immediate `(,operator (logand ,word 1) 1))
    ('heap `(,operator (logand ,word 1) 0))
    ('nil `(,operator ,word ,(nelisp-value-layout-constant :nil)))
    ('t `(,operator ,word ,(nelisp-value-layout-constant :t)))
    ('fixnum `(,operator (logand ,word ,(nelisp-value-layout-constant :fixnum-mask))
                         ,(nelisp-value-layout-constant :fixnum-tag)))
    ((guard (let ((guard (plist-get (cdr (assq nelisp-value-layout-profile
                                                 nelisp-value-layout--profiles))
                                      :null-guard)))
              (or (eq class guard) (and (consp guard) (memq class guard))
                  (and (eq guard 'vectorlike) (memq class '(symbol float))
                       (= (nelisp-value-layout-constant (nelisp-value-layout--class-key class))
                          (nelisp-value-layout-constant :vectorlike))))))
     (let* ((w (if (symbolp word) word (make-symbol "word")))
            (tag (nelisp-value-layout-constant
                  (nelisp-value-layout--class-key class)))
            (test (if (nelisp-value-layout--split-object-classes-p)
                      `(if (= (logand ,w 7) ,tag)
                           (if (< ,w 8) ,(if (eq operator '=) 0 1)
                             ,(if (eq operator '=) 1 0))
                         ,(if (eq operator '=) 0 1))
                    `(if (< ,w 8) ,(if (eq operator '=) 0 1)
                       (,operator (logand ,w 7) ,tag)))))
       (if (eq w word) test `(let* ((,w ,word)) ,test))))
    (_ `(,operator (logand ,word 7)
                   ,(or (nelisp-value-layout-constant (nelisp-value-layout--class-key class))
                        (error "No WORD of class %S in %S" class
                               nelisp-value-layout-profile))))))

(defun nelisp-value-layout--lower-form (form)
  "Return the primitive form of the value-word FORM, operands already lowered."
  (pcase form
    (`(vw-known-string-data ,word)
     (if (nelisp-value-layout--split-object-classes-p)
         (nelisp-value-layout--known-string-data word)
       `(str-data-ptr ,word)))
    (`(vw-known-string-byte-at ,word ,index)
     (if (nelisp-value-layout--split-object-classes-p)
         `(ptr-read-u8 ,(nelisp-value-layout--known-string-data word) ,index)
       `(str-byte-at ,word ,index)))
    (`(vw-is ,class ,word) (nelisp-value-layout--test '= class word))
    (`(vw-isnt ,class ,word) (nelisp-value-layout--test '/= class word))
    (`(vw-both-immediate ,left ,right)
     (if (nelisp-value-layout-constant :immediate-bit)
         `(= (logand (logand ,left ,right) 1) 1)
       `(if ,(nelisp-value-layout--test '= 'immediate left)
            ,(nelisp-value-layout--test '= 'immediate right) 0)))
    ;; A caller with precomputed class bits retains its original test on v1.
    (`(vw-class-is ,class ,bits ,word)
     (if (and (eq class 'vectorlike) (nelisp-value-layout--split-object-classes-p))
         (nelisp-value-layout--test '= class word)
       `(= ,bits ,(nelisp-value-layout-constant (nelisp-value-layout--class-key class)))))
    (`(vw-tag ,class) (nelisp-value-layout-constant (nelisp-value-layout--class-key class)))
    ;; The flat image writer temporarily stores its string relocation index
    ;; in the property field as a raw odd word ending in 5 or 7. Under v1
    ;; that is an immediate; the split layout must not trace tag 7 as Float.
    (`(vw-string-property-p ,word ,dump-mode)
     (if (nelisp-value-layout--split-object-classes-p)
         `(if (= ,dump-mode 0) (/= ,word 0)
            (if (= (logand ,word 5) 5) 0 (/= ,word 0)))
       `(/= ,word 0)))
    (`(vw-bits ,word)
     `(logand ,word ,(if (nelisp-value-layout-constant :immediate-bit) 6 7)))
    (`(vw-addr ,class ,word)
     (if (and (eq class 'vectorlike) (nelisp-value-layout--split-object-classes-p))
         `(logand ,word -8)
       `(- ,word ,(nelisp-value-layout-constant (nelisp-value-layout--class-key class)))))
    (`(vw-ref ,class ,address)
     `(+ ,address ,(nelisp-value-layout-constant (nelisp-value-layout--class-key class))))
    (`(vw-ref ,class ,address ,(and offset (pred integerp)))
     `(+ ,address ,(+ offset (nelisp-value-layout-constant
                              (nelisp-value-layout--class-key class)))))
    (`(vw-retag ,from ,to ,word)
     `(+ ,word ,(- (nelisp-value-layout-constant (nelisp-value-layout--class-key to))
                   (nelisp-value-layout-constant (nelisp-value-layout--class-key from)))))
    ;; A mixed object header uses the actual class in split layouts.  The
    ;; optional WORD keeps v1's constant displacement unchanged.
    (`(vw-off vectorlike-only ,(and field (pred integerp)) ,_word)
     (- field (nelisp-value-layout-constant :vectorlike)))
    (`(vw-off vectorlike ,(and field (pred integerp)) ,word)
     (if (nelisp-value-layout--split-object-classes-p)
         `(- ,field (logand ,word 7))
       (- field (nelisp-value-layout-constant :vectorlike))))
    (`(vw-off ,class ,(and field (pred integerp)))
     (- field (nelisp-value-layout-constant (nelisp-value-layout--class-key class))))
    (`(vw-fixnum-width) (- 64 (nelisp-value-layout-constant :fixnum-shift)))
    (`(vw-fixnum-width -1) (- (nelisp-value-layout-constant :fixnum-shift) 64))
    (`(vw-fixnum-shift ,(and extra (pred integerp)))
     (+ extra (nelisp-value-layout-constant :fixnum-shift)))
    (`(vw-fixnum-shr ,word)
     `(shr ,word ,(nelisp-value-layout-constant :fixnum-shift)))
    ;; Preserve signed division code shape for existing WORD-map readers.
    (`(vw-fixnum-div ,word)
     `(/ (- ,word ,(nelisp-value-layout-constant :fixnum-tag))
         ,(ash 1 (nelisp-value-layout-constant :fixnum-shift))))
    (`(vw-fixnum-delta ,(and number (pred integerp)))
     (ash number (nelisp-value-layout-constant :fixnum-shift)))
    (`(vw-fixnum-literal ,(and number (pred integerp)))
     (+ (ash number (nelisp-value-layout-constant :fixnum-shift))
        (nelisp-value-layout-constant :fixnum-tag)))
    (`(vw-fixnum-word-min)
     (+ (- (ash 1 63)) (nelisp-value-layout-constant :fixnum-tag)))
    (`(vw-fixnum-word-max)
     (+ (- (ash 1 63) (ash 1 (nelisp-value-layout-constant :fixnum-shift)))
        (nelisp-value-layout-constant :fixnum-tag)))
    (`(vw-fixnum-min) (- (ash 1 (- 63 (nelisp-value-layout-constant :fixnum-shift)))))
    (`(vw-fixnum-max) (1- (ash 1 (- 63 (nelisp-value-layout-constant :fixnum-shift)))))
    (`(vw-fixnum-limit) (ash 1 (- 63 (nelisp-value-layout-constant :fixnum-shift))))
    (`(vw-fixnum-scale-shl ,number)
     `(shl ,number ,(nelisp-value-layout-constant :fixnum-shift)))
    (`(vw-fixnum-sar ,word)
     `(sar ,word ,(nelisp-value-layout-constant :fixnum-shift)))
    (`(vw-fixnum ,number) (nelisp-value-layout-fixnum number))
    ;; The same WORD with a shift: the emitted instruction differs.
    (`(vw-fixnum-shl ,number)
     `(+ (shl ,number ,(nelisp-value-layout-constant :fixnum-shift))
         ,(nelisp-value-layout-constant :fixnum-tag)))
    (`(vw-exit) (nelisp-value-layout-constant :exit))
    (`(vw-decline) (nelisp-value-layout-constant :decline))
    (`(vw-tiny ,word) `(< ,word 8))
    (`(vw-pin-small ,word) `(< ,word ,(+ (ash 65536 (nelisp-value-layout-constant :fixnum-shift))
                                         (nelisp-value-layout-constant :fixnum-tag))))
    (`(vw-null-page ,word) `(< ,word 4096))
    (`(vw-slot) nelisp-value-layout-slot-bytes)
    (`(vw-nil) (nelisp-value-layout-constant :nil))
    (`(vw-t) (nelisp-value-layout-constant :t))
    (_ (error "Malformed value-word form: %S" form))))

(defconst nelisp-value-layout-forms
  '(vw-known-string-data vw-known-string-byte-at vw-is vw-isnt vw-class-is vw-both-immediate vw-tag vw-bits vw-string-property-p vw-addr vw-ref vw-retag vw-off vw-fixnum vw-fixnum-shl vw-fixnum-sar
    vw-fixnum-min vw-fixnum-max vw-fixnum-limit vw-fixnum-scale-shl
    vw-fixnum-literal vw-fixnum-word-min vw-fixnum-word-max vw-fixnum-delta vw-fixnum-shift vw-fixnum-shr vw-fixnum-div vw-fixnum-width
    vw-slot vw-nil vw-t vw-exit vw-decline vw-tiny vw-pin-small vw-null-page)
  "Heads of the value-word forms.")

(defun nelisp-value-layout-lower (source)
  "Return SOURCE with every value-word form replaced by primitive forms.
Quoted data stays as it is, and an unchanged subtree is returned `eq'."
  (if (or (not (consp source)) (eq (car source) 'quote))
      ;; Not `function' as well: units have locals of that name.
      source
    (let ((tail source) (new nil) (changed nil))
      ;; Walk the spine in a loop: a unit is a list of thousands of forms.
      (while (consp tail)
        (let* ((old (car tail)) (item (nelisp-value-layout-lower old)))
          (unless (eq old item) (setq changed t))
          (push item new))
        (setq tail (cdr tail)))
      (let ((form (if changed (nconc (nreverse new) tail) source)))
        (if (memq (car form) nelisp-value-layout-forms)
            (nelisp-value-layout--lower-form form)
          form)))))

(defun nelisp-value-layout-require-runtime ()
  "Refuse a profile no complete runtime can use, such as doc252 today.
It needs the status and collector migrations (step 0 and step B)."
  (unless (nelisp-value-layout-constant :runtime)
    (error "Value layout %S needs step 0 and step B; generators only"
           nelisp-value-layout-profile)))

;; On the host the forms are macros with the same lowering, so a test can
;; evaluate a definition taken from a native unit as it is written.
(dolist (head nelisp-value-layout-forms)
  (defalias head
    (cons 'macro
          (lambda (&rest args) (nelisp-value-layout-lower (cons head args))))))

(provide 'nelisp-value-layout)
;;; nelisp-value-layout.el ends here
