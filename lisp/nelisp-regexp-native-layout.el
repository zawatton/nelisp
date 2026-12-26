;;; nelisp-regexp-native-layout.el --- Native character context ABI -*- lexical-binding: t; -*-
;; Capture vector roots, shared by the compiler/context helpers and host builder.
;; Slots 0..459 retain the existing capture/ASCII-map layout; 460..464 retain
;; buffer/category context. No additional raw scratch region is allocated.
(require 'nelisp-native-char-layout)
(defconst nelisp-rx-context-map-slot 204)
(defconst nelisp-rx-context-syntax-slot 465)
(defconst nelisp-rx-context-scripts-slot 466)
(defconst nelisp-rx-context-categories-slot 467)
(defconst nelisp-rx-context-combining-slot 468)
(defconst nelisp-rx-context-separating-slot 469)
(defconst nelisp-rx-context-case-owner-slot 470)
(defconst nelisp-rx-context-syntax-state-slot 471)
(defconst nelisp-rx-context-length 472)
;; Registers of up to 256 groups take slots 0..511 and may cover the context
;; (slots 204..471).  The matcher saves it at the spill slot first and sets the
;; last slot to 1; the next preparation of a context restores it.
(defconst nelisp-rx-context-spill-slot 512)
(defconst nelisp-rx-capture-length 781)
(defconst nelisp-rx-case-owner-syntax-slot nelisp-nk-table-owner-payload-slot)
(defconst nelisp-rx-case-owner-length nelisp-nk-table-owner-payload-length)
(defconst nelisp-rx-posix-words 35)
;; SET4 keeps its original ASCII bitmap/width. Its formerly 0/1 high word
;; may carry a live POSIX mask, reached only after a non-ASCII byte.
(defconst nelisp-rx-posix-bitmap-flag #x80000000)
(defconst nelisp-rx-posix-negate-flag #x40000000)
(defconst nelisp-rx-posix-mask #x3fffffff)
;; Raw scratch regions; offsets and capacities are declared only here.
(defconst nelisp-rx-scratch-undo-offset 8192)
(defconst nelisp-rx-scratch-frames-offset 1056768)
(defconst nelisp-rx-scratch-category-offset 3160000)
(defconst nelisp-rx-scratch-category-ascii-offset 3160008)
(defconst nelisp-rx-scratch-env-offset 3160016)
(defconst nelisp-rx-scratch-category-wide-offset 3160024)
(defconst nelisp-rx-scratch-canonical-offset 3160032)
;; Three words: the last syntax interval read [START END VALUE].
(defconst nelisp-rx-scratch-interval-offset 3160040)
(defconst nelisp-rx-scratch-prefix-stamp-offset 3160080)
(defconst nelisp-rx-scratch-gap-offset 3160100)
;; Byte position of point in the subject, -1 when it is not in it (opcode 39).
(defconst nelisp-rx-scratch-point-offset 3160160)
(defconst nelisp-rx-scratch-decline-opcode-offset 3160200)
(defconst nelisp-rx-scratch-prefix-visits-offset 3170000)
(defconst nelisp-rx-scratch-prefix-classes-offset 3195000)
(defconst nelisp-rx-scratch-minimum-bytes 3200000)
(defconst nelisp-rx-scratch-prefix-visit-count 6000)
(defmacro nelisp-rx-property-free-layout (part &optional program)
  "Expand a proof-layout PART without requiring host variable evaluation.
The prelude compiler imports macro definitions without executing defconsts.
Keep the bit declaration here and return the same literal test everywhere."
  (let* ((bit 18) (flag (ash 1 bit)) (byte (+ 8 (/ bit 8)))
         (mask (ash 1 (% bit 8))))
    (cond ((eq part 'bit) bit) ((eq part 'flag) flag)
          ((eq part 'byte) byte) ((eq part 'mask) mask)
          ((eq part 'test) `(not (= 0 (logand (aref ,program ,byte) ,mask))))
          (t (error "Unknown regexp proof layout part: %S" part)))))
(defconst nelisp-rx-property-free-bit (nelisp-rx-property-free-layout bit))
(defconst nelisp-rx-property-free-flag (nelisp-rx-property-free-layout flag))
(defconst nelisp-rx-property-free-byte (nelisp-rx-property-free-layout byte))
(defconst nelisp-rx-property-free-mask (nelisp-rx-property-free-layout mask))
(defconst nelisp-rx-anchored-flag 1)
(defconst nelisp-rx-first-map-flag 2)
(defconst nelisp-rx-fold-flag 4)
(defconst nelisp-rx-wide-literal-flag 8)
(defconst nelisp-rx-syntax-assert-flag 16)
(defconst nelisp-rx-syntax-class-flag 32)
(defconst nelisp-rx-posix-syntax-flag 64)
(defconst nelisp-rx-starter-proof-flag 128)
(defconst nelisp-rx-bol-start-flag 256)
(defconst nelisp-rx-high-class-flag 512)
(defconst nelisp-rx-word-skip-flag 1024)
(defconst nelisp-rx-exact-literal-flag 4096)
(defconst nelisp-rx-category-flag 16384)
(defconst nelisp-rx-category-first-flag 32768)
(defconst nelisp-rx-category-suffix-flag 65536)
(defconst nelisp-rx-category-union-flag 131072)
(defconst nelisp-rx-canonical-flag 524288
  "The program compares through the canonical table of a custom case table.")
(defconst nelisp-rx-case-class-flag 1048576
  "The program's ASCII maps depend on the case table: [:lower:] or [:upper:].
A cached program compiled without folding expires with the buffer or table.")
(defconst nelisp-rx-line-start-flag 4194304
  "The program begins with the lazy `.*?' of any character but newline.
A forward search that fails at one position fails at every later position
of the same line, so it goes on after the next newline.")
(defconst nelisp-rx-program-flags
  (list nelisp-rx-anchored-flag nelisp-rx-first-map-flag nelisp-rx-fold-flag
        nelisp-rx-wide-literal-flag nelisp-rx-syntax-assert-flag
        nelisp-rx-syntax-class-flag nelisp-rx-posix-syntax-flag
        nelisp-rx-starter-proof-flag nelisp-rx-bol-start-flag
        nelisp-rx-high-class-flag nelisp-rx-word-skip-flag
        nelisp-rx-exact-literal-flag nelisp-rx-category-flag
        nelisp-rx-category-first-flag nelisp-rx-category-suffix-flag
        nelisp-rx-category-union-flag nelisp-rx-property-free-flag
        nelisp-rx-canonical-flag nelisp-rx-case-class-flag
        nelisp-rx-line-start-flag)
  "Every bit of the program flags word.")
(let ((seen 0))
  (dolist (flag nelisp-rx-program-flags)
    (unless (= 0 (logand seen flag))
      (error "Regexp program flags overlap: %d" flag))
    (setq seen (logior seen flag))))
(defconst nelisp-rx-execution-flags-mask
  (logior (1- nelisp-rx-property-free-flag) nelisp-rx-canonical-flag
          nelisp-rx-line-start-flag)
  "Execution flags only; compiler proofs must not select VM setup paths.")
(provide 'nelisp-regexp-native-layout)
