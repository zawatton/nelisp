;;; nelisp-arm64-branch-range-test.el --- arm64 BL range / literal hoist regression -*- lexical-binding: t; -*-

;; Ledger criterion S3.1 (tools/ai/ci-speedup-progress.org): the macOS
;; stage-d leg failed with
;;   nelisp-asm-arm64-error :branch-out-of-range -184546428
;; because on aarch64 targets driver.o embedded ~40 MB of REPL-prelude string
;; literals as ~176 MB of mov/store code, past the +-128 MiB reach of BL.
;; Fix ee11327d8 hoists large literals to rodata on aarch64 as on x86_64.
;;
;; Two properties are pinned here, both without a native build:
;;  1. the assembler still rejects a BL beyond +-128 MiB (failure mode), and
;;  2. on aarch64 targets, the unit's text size is O(1) in the literal length
;;     (red before ee11327d8, where it grew by ~4.4 words per 8 bytes).

(require 'ert)
(require 'cl-lib)

(defconst nelisp-arm64-range-test--dir
  (file-name-directory (or load-file-name buffer-file-name)))

(dolist (directory '("../lisp" "../src" "../scripts"))
  (add-to-list 'load-path (expand-file-name directory nelisp-arm64-range-test--dir)))
(require 'bytecomp)
(require 'nelisp-asm-arm64)
(require 'nelisp-aot-compiler)
(require 'nelisp-standalone-watcher-safe)
(require 'nelisp-static-linker)
(require 'nelisp-standalone-arena-rewrite)
(require 'nelisp-version)
(require 'nelisp-runtime-reload-abi)
(require 'nelisp-cc-fxir-native)

(defvar nelisp-standalone--repo-root
  (expand-file-name ".." nelisp-arm64-range-test--dir))

;; Load only the build-script definitions reachable from the roots below (the
;; same technique as nelisp-standalone-build-trace-test.el); no build runs.
(defun nelisp-arm64-range-test--load-closure (file roots)
  "Evaluate the top-level definitions of FILE reachable from ROOTS."
  (let ((table (make-hash-table :test #'eq)) (order nil)
        (seen (make-hash-table :test #'eq)) (todo (copy-sequence roots))
        (wanted nil))
    (with-temp-buffer
      (insert-file-contents file)
      (goto-char (point-min))
      (condition-case nil
          (while t
            (let ((form (read (current-buffer))))
              (when (and (consp form) (memq (car form) '(defun defmacro defvar defconst))
                         (symbolp (cadr form)))
                (unless (gethash (cadr form) table) (push (cadr form) order))
                (puthash (cadr form) (append (gethash (cadr form) table) (list form))
                         table))))
        (end-of-file nil)))
    (setq order (nreverse order))
    (while todo
      (let ((name (pop todo)))
        (unless (gethash name seen)
          (puthash name t seen)
          (when (gethash name table)
            (push name wanted)
            (let ((stack (list (gethash name table))))
              (while stack
                (let ((x (pop stack)))
                  (cond ((and x (symbolp x)) (when (gethash x table) (push x todo)))
                        ((consp x) (push (car x) stack)
                                   (when (cdr x) (push (cdr x) stack)))))))))))
    (dolist (name order)
      (when (memq name wanted)
        (dolist (form (gethash name table))
          (if (or (memq name roots) (memq (car form) '(defun defmacro)))
              (eval form t)
            (condition-case nil (eval form t) (error nil))))))))

(defvar nelisp-standalone--target)
(nelisp-arm64-range-test--load-closure
 (expand-file-name "../scripts/nelisp-standalone-build.el" nelisp-arm64-range-test--dir)
 '(nelisp-standalone--compile-to-unit
   nelisp-standalone--hoist-large-str-lits
   nelisp-standalone--str-lit-blob-min))

;;; Assembler failure mode

(defconst nelisp-arm64-range-test--bl-reach (ash 1 27)
  "BL imm26 reaches [-2^27, 2^27 - 4] bytes (+-128 MiB).")

(defun nelisp-arm64-range-test--resolve-bl (label-pos)
  "Assemble one BL at slot 0 whose label is moved to LABEL-POS, then resolve."
  (let ((buf (nelisp-asm-arm64-make-buffer)))
    (nelisp-asm-arm64-bl buf 'far)
    (setq buf (nelisp-asm-arm64-define-label buf 'far))
    (setcdr (assq 'far (nelisp-asm-arm64-buffer-labels buf)) label-pos)
    (nelisp-asm-arm64-resolve-fixups buf)
    (nelisp-asm-arm64-buffer-bytes buf)))

(ert-deftest nelisp-arm64-range-bl-accepts-limit-rejects-beyond ()
  (let ((reach nelisp-arm64-range-test--bl-reach))
    ;; Just inside, forward and backward.
    (should (nelisp-arm64-range-test--resolve-bl (- reach 4)))
    (should (nelisp-arm64-range-test--resolve-bl (- reach)))
    ;; One instruction word beyond, forward and backward.
    (should (equal (should-error (nelisp-arm64-range-test--resolve-bl reach)
                                 :type 'nelisp-asm-arm64-error)
                   `(nelisp-asm-arm64-error :branch-out-of-range ,reach :at-slot 0)))
    (should (equal (cadr (should-error (nelisp-arm64-range-test--resolve-bl (- (- reach) 4))
                                       :type 'nelisp-asm-arm64-error))
                   :branch-out-of-range))
    ;; The displacement reported by the macOS stage-d CI failure.
    (should (equal (should-error (nelisp-arm64-range-test--resolve-bl -184546428)
                                 :type 'nelisp-asm-arm64-error)
                   '(nelisp-asm-arm64-error :branch-out-of-range -184546428 :at-slot 0)))))

;;; Literal text size on aarch64 targets

(defun nelisp-arm64-range-test--unit-text (target literal-length &optional unhoisted)
  "Return (TEXT-BYTES . HOISTED-BLOBS) for a unit holding one big literal.
The literal is LITERAL-LENGTH bytes long.  With UNHOISTED the hoisting pass is
skipped, which is what aarch64 targets effectively did before ee11327d8."
  (let* ((nelisp-standalone--target target)
         (lit (make-string literal-length ?a))
         (source `(seq (defun f () (sexp-write-str-lit 'slot ,lit))
                       (defun g () 1)))
         (hoisted (if unhoisted (list source)
                    (nelisp-standalone--hoist-large-str-lits source "lit")))
         (unit (let ((inhibit-message t) (message-log-max nil))
                 (nelisp-standalone--compile-to-unit "f.o" (car hoisted)))))
    (cons (length (cdr (assq 'text (plist-get unit :sections)))) (cdr hoisted))))

(ert-deftest nelisp-arm64-range-text-is-constant-in-literal-length ()
  (dolist (target '(macos-aarch64 linux-aarch64))
    (let* ((small (nelisp-arm64-range-test--unit-text target (* 1024 1024)))
           (large (nelisp-arm64-range-test--unit-text target (* 8 1024 1024))))
      ;; The literal leaves the text as one rodata blob ...
      (should (= (length (cdr small)) 1))
      (should (= (length (cdr large)) 1))
      (should (>= (length (cdr (car (cdr large)))) (* 8 1024 1024)))
      ;; ... so growing it by 7 MiB adds (almost) nothing to the text.
      (should (< (abs (- (car large) (car small))) 1024))
      (should (< (car large) 4096)))))

(ert-deftest nelisp-arm64-range-unhoisted-text-is-linear-in-literal ()
  "Document why the hoist is required: unhoisted code is linear in the literal.
At this rate (a few text bytes per literal byte) the tens of MB of REPL
prelude literals in driver.o grow the text to the order of the 128 MiB BL
reach, which is how the macOS stage-d leg overflowed."
  (dolist (target '(macos-aarch64 linux-aarch64))
    (let* ((n (* 64 1024))
           (unhoisted (car (nelisp-arm64-range-test--unit-text target n t)))
           (hoisted (car (nelisp-arm64-range-test--unit-text target n))))
      (should (> unhoisted (* 2 n)))
      (should (> unhoisted (* 100 hoisted))))))

;; The macOS leg failed with :adr-out-of-range -1671980 once one unit's text
;; passed 1 MiB between an `addr-of' and its function (2026-12-25), and again
;; with -34595312 once that passed what two page additions reach (2026-12-28).
(defun nelisp-arm64-range-test--word (bytes at)
  "Return the little-endian 32-bit word at AT of BYTES."
  (let ((v 0))
    (dotimes (i 4 v)
      (setq v (logior v (ash (aref bytes (+ at i)) (* 8 i)))))))

(defun nelisp-arm64-range-test--adr-far-target (bytes slot &optional base)
  "Return the address the three-word load at SLOT of BYTES computes.
BYTES is taken to be loaded at BASE (default 0)."
  (let* ((adr (nelisp-arm64-range-test--word bytes slot))
         (movz (nelisp-arm64-range-test--word bytes (+ slot 4)))
         (add (nelisp-arm64-range-test--word bytes (+ slot 8)))
         (imm (logior (logand (ash adr -29) 3)
                      (ash (logand (ash adr -5) #x7FFFF) 2)))
         (address (+ (or base 0) slot
                     (if (>= imm (ash 1 20)) (- imm (ash 1 21)) imm)))
         (step (ash (logand (ash movz -5) #xFFFF) 16)))
    ;; ADR x3; MOVZ x16, #_, LSL #16; ADD or SUB x3, x3, x16.
    (should (= (logand adr #x9F00001F) #x10000003))
    (should (= (logand movz #xFFE0001F) #xD2A00010))
    (should (memq add '(#x8B100063 #xCB100063)))
    (if (= add #xCB100063) (- address step) (+ address step))))

(defun nelisp-arm64-range-test--patch-far (disp &optional slot reg)
  "Return a vector with an `adr-far' load of REG patched at SLOT for DISP."
  (let* ((slot (or slot 0))
         (vec (make-vector (+ slot 12) 0)))
    ;; ADR with an empty immediate, then the two words to fill in.
    (aset vec slot (or reg 3))
    (aset vec (+ slot 3) #x10)
    (nelisp-asm-arm64-patch-adr-far vec slot disp)
    vec))

(ert-deftest nelisp-arm64-adr-far-reaches-four-gibibytes ()
  (dolist (distance '(0 4 4092 4095 4096 4097 65532 65536 1048572 1048576
                      1671980 33546240 34595312 134217728 4294901760
                      4294967292 4295950332))
    (dolist (disp (list distance (- distance)))
      (dolist (slot '(0 4 4088 4092 4096 16380))
        ;; The load address need not be page aligned.
        (dolist (base '(0 #x1234 #x100000000))
          (should (= (nelisp-arm64-range-test--adr-far-target
                      (nelisp-arm64-range-test--patch-far disp slot) slot base)
                     (+ base slot disp))))))))

(ert-deftest nelisp-arm64-adr-far-known-words ()
  ;; Words worked out by hand from the A64 encodings of ADR, MOVZ, ADD and
  ;; SUB (shifted register).
  (cl-flet ((words (disp &optional reg)
              (let ((vec (nelisp-arm64-range-test--patch-far disp 0 reg)))
                (mapcar (lambda (at) (nelisp-arm64-range-test--word vec at))
                        '(0 4 8)))))
    (should (equal (words 0) '(#x10000003 #xD2A00010 #x8B100063)))
    (should (equal (words 4096) '(#x10008003 #xD2A00010 #x8B100063)))
    (should (equal (words -34595312) '(#x10F8F083 #xD2A041F0 #xCB100063)))
    ;; x16 cannot be its own scratch register.
    (should (equal (words 65536 16) '(#x10000010 #xD2A00031 #x8B110210)))))

(ert-deftest nelisp-arm64-adr-far-rejects-past-the-reach ()
  (dolist (disp '(4295950336 -4295950340))
    (should (equal (cadr (should-error (nelisp-arm64-range-test--patch-far disp)
                                       :type 'nelisp-asm-arm64-error))
                   :adr-out-of-range)))
  (should (nelisp-arm64-range-test--patch-far -4295950336)))

(ert-deftest nelisp-arm64-addr-of-uses-the-far-load ()
  "Both fixup resolvers agree on a unit that takes a function's address."
  (let ((buf (nelisp-asm-arm64-make-buffer)))
    (nelisp-asm-arm64-define-label buf 'f)
    (nelisp-asm-arm64--emit-word buf 0)
    (nelisp-asm-arm64-adr-far buf 'x3 'f)
    (let ((linked (car (nelisp-standalone--arm64-link-unit-text+relocs buf))))
      (should (= (nelisp-arm64-range-test--adr-far-target linked 4) 0))
      (should (equal linked (nelisp-asm-arm64-resolve-fixups buf))))))

;; The arm64 byte-code loop once held x86 call, ret, push and pop bytes, so
;; every later instruction was misaligned and the link failed (2026-12-28).
(defvar vmp--a64)
(ert-deftest nelisp-arm64-vmproto-emits-whole-words ()
  (load (expand-file-name "../scripts/nelisp-vmproto" nelisp-arm64-range-test--dir)
        nil t)
  (let* ((vmp--a64 t)
         (result (nelisp-vmproto-text)))
    (ignore result)
    (should (= 0 (% vmp--pos 4)))
    (dolist (reloc vmp--relocs)
      (should (= 0 (% (plist-get reloc :offset) 4))))))

(provide 'nelisp-arm64-branch-range-test)
;;; nelisp-arm64-branch-range-test.el ends here
