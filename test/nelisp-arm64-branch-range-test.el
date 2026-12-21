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
   nelisp-standalone--str-lit-blob-min
   nelisp-standalone--arm64-link-unit-text+relocs
   nelisp-standalone--vmproto-p
   nelisp-standalone--vmproto-backend
   nelisp-standalone--gc-regs-unit
   nelisp-standalone--gc-regs-arm64-frame
   nelisp-standalone--arm64-ldst-pair
   nelisp-standalone--reader-repl-prelude-forms))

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

;;; Far addr-of (ADR+NOP, rewritten to ADRP+ADD beyond +-1 MiB)

(defun nelisp-arm64-range-test--adr-buf (kind pad-words)
  "Buffer: KIND (`far' or `plain') ADR x3 -> `target', PAD-WORDS NOPs, `target'."
  (let ((buf (nelisp-asm-arm64-make-buffer)))
    (if (eq kind 'far)
        (nelisp-asm-arm64-adr-far buf 'x3 'target)
      (nelisp-asm-arm64-adr buf 'x3 'target))
    (nelisp-asm-arm64-benchmark-emit buf (* 4 pad-words))
    (nelisp-asm-arm64-define-label buf 'target)))

(defun nelisp-arm64-range-test--word (text slot)
  (nelisp-asm-arm64--read-word-le (vconcat text) slot))

(ert-deftest nelisp-arm64-range-adr-far-near-is-adr-plus-nop ()
  (let* ((buf (nelisp-arm64-range-test--adr-buf 'far 10))
         (linked (nelisp-standalone--arm64-link-unit-text+relocs buf '("target")))
         (text (car linked)))
    (should (= (length text) (+ 8 40)))
    ;; Target at byte 48: imm = 48 -> immhi = 12 (bits 23:5), immlo = 0.
    (should (= (nelisp-arm64-range-test--word text 0)
               (logior #x10000000 (ash 12 5) 3)))
    (should (= (nelisp-arm64-range-test--word text 4) #xD503201F))
    (should-not (cdr linked))
    ;; The plain resolver patches the same ADR and keeps the NOP.
    (let ((plain (nelisp-asm-arm64-resolve-fixups
                  (nelisp-arm64-range-test--adr-buf 'far 10))))
      (should (equal (substring plain 0 8) (substring text 0 8))))))

(ert-deftest nelisp-arm64-range-adr-far-beyond-1mib-is-adrp-add ()
  (let* ((pad (/ (* 2 1024 1024) 4))
         (buf (nelisp-arm64-range-test--adr-buf 'far pad))
         (linked (nelisp-standalone--arm64-link-unit-text+relocs buf '("target")))
         (text (car linked)) (relocs (cdr linked)))
    (should (= (nelisp-arm64-range-test--word text 0) (logior #x90000000 3)))
    (should (= (nelisp-arm64-range-test--word text 4)
               (logior #x91000000 (ash 3 5) 3)))
    (should (equal (mapcar (lambda (r) (list (plist-get r :type) (plist-get r :offset)
                                             (plist-get r :symbol)))
                           relocs)
                   '((adr-prel-pg-hi21 0 "target") (add-abs-lo12-nc 4 "target"))))
    ;; The target must be an exported symbol of the unit.
    (should-error (nelisp-standalone--arm64-link-unit-text+relocs
                   (nelisp-arm64-range-test--adr-buf 'far pad) nil)
                 :type 'nelisp-asm-arm64-error)
    ;; The plain resolver has no relocations to fall back on.
    (should (eq (cadr (should-error
                       (nelisp-asm-arm64-resolve-fixups
                        (nelisp-arm64-range-test--adr-buf 'far pad))
                       :type 'nelisp-asm-arm64-error))
                :adr-out-of-range))))

(ert-deftest nelisp-arm64-range-lone-adr-stays-strict ()
  (let ((pad (/ (* 2 1024 1024) 4)))
    (dolist (resolve
             (list #'nelisp-asm-arm64-resolve-fixups
                   #'nelisp-standalone--arm64-link-unit-text+relocs))
      (should (eq (cadr (should-error
                         (funcall resolve (nelisp-arm64-range-test--adr-buf 'plain pad))
                         :type 'nelisp-asm-arm64-error))
                  :adr-out-of-range)))))

;;; The fast byte-code loop is linked on x86-64 and aarch64

(ert-deftest nelisp-arm64-range-vmproto-unit-per-target ()
  (load (expand-file-name "../scripts/nelisp-vmproto.el" nelisp-arm64-range-test--dir)
        nil t t)
  (should (nelisp-standalone--vmproto-p 'linux-x86_64))
  (should (nelisp-standalone--vmproto-p 'macos-aarch64))
  (should (nelisp-standalone--vmproto-p 'linux-aarch64))
  (should (eq (nelisp-standalone--vmproto-backend 'macos-aarch64) 'arm64))
  (should (eq (nelisp-standalone--vmproto-backend 'windows-x86_64) 'x86-64))
  (should-not (nelisp-standalone--vmproto-backend 'plan9-mips))
  (let* ((arm (nelisp-vmproto-unit 'arm64))
         (x86 (nelisp-vmproto-unit))
         (arm-text (cdr (assq 'text (plist-get arm :sections))))
         (arm-data (cdr (assq 'data (plist-get arm :sections)))))
    ;; ARM64: real loop text (4-byte words), mode word 2 (the default), BL/ADRP-style relocations, no pc32.
    (should (and arm-text (> (length arm-text) 10000) (= 0 (% (length arm-text) 4))))
    (should (= (length arm-data)
               (length (cdr (assq 'data (plist-get x86 :sections))))))
    (should (= 2 (aref arm-data 0)))
    (should (plist-get arm :relocs))
    (should-not (cl-some (lambda (r) (eq (plist-get r :type) 'pc32)) (plist-get arm :relocs)))
    (should (cl-every (lambda (r) (memq (plist-get r :type) '(b26-pc adr-prel-pg-hi21 add-abs-lo12-nc)))
                      (plist-get arm :relocs)))
    (should (equal (sort (mapcar (lambda (r) (plist-get r :name)) (plist-get arm :symbols)) #'string<)
                   '("nl_vmproto_mode" "wf_vmproto_run")))
    ;; x86-64 keeps its loop text, pc32 relocations and mode word 2.
    (should (assq 'text (plist-get x86 :sections)))
    (should (cl-some (lambda (r) (eq (plist-get r :type) 'pc32)) (plist-get x86 :relocs)))
    (should (= 2 (aref (cdr (assq 'data (plist-get x86 :sections))) 0)))))

;;; arm64 nl_gc_scan_regs spills x19-x30 (the new loop keeps live values in x19-x24)

(defun nelisp-arm64-range-test--decode-pairs (text)
  "Return (:stp REGS :ldp REGS :p0-sp BOOL) from the 4-byte words of TEXT.
Only STP/LDP (signed offset, 64-bit) on sp are decoded."
  (let (stp ldp p0)
    (dotimes (i (/ (length text) 4))
      (let* ((w (logior (aref text (* 4 i)) (ash (aref text (+ 1 (* 4 i))) 8)
                        (ash (aref text (+ 2 (* 4 i))) 16) (ash (aref text (+ 3 (* 4 i))) 24)))
             (pair (list (logand w 31) (logand (ash w -10) 31) (logand (ash w -15) 127))))
        (when (= (logand w #xFFC003E0) (logior #xA9000000 (ash 31 5)))
          (push (list (nth 0 pair) (nth 1 pair) (nth 2 pair)) stp))
        (when (= (logand w #xFFC003E0) (logior #xA9400000 (ash 31 5)))
          (push (list (nth 0 pair) (nth 1 pair) (nth 2 pair)) ldp))
        ;; add x0, sp, #0
        (when (= w #x910003E0) (setq p0 t))))
    (list :stp (nreverse stp) :ldp (nreverse ldp) :p0-sp p0)))

(defun nelisp-arm64-range-test--frame-ok (decoded)
  "Non-nil when DECODED stores and reloads x19-x30 at distinct words and P0 = sp."
  (let ((need (number-sequence 19 30)))
    (cl-flet ((slots (pairs)
                (let (acc)
                  (dolist (p pairs)
                    (push (cons (nth 0 p) (nth 2 p)) acc)
                    (push (cons (nth 1 p) (1+ (nth 2 p))) acc))
                  (sort acc (lambda (a b) (< (car a) (car b)))))))
      (let ((s (slots (plist-get decoded :stp))) (l (slots (plist-get decoded :ldp))))
        (and (plist-get decoded :p0-sp)
             (equal (mapcar #'car s) need)
             (equal s l)
             (= 12 (length (delete-dups (mapcar #'cdr s)))))))))

(ert-deftest nelisp-arm64-gc-regs-spills-callee-saved ()
  (let* ((nelisp-standalone--target 'macos-aarch64)
         (unit (nelisp-standalone--gc-regs-unit))
         (text (cdr (assq 'text (plist-get unit :sections))))
         (decoded (nelisp-arm64-range-test--decode-pairs text)))
    (should (nelisp-arm64-range-test--frame-ok decoded))
    ;; x86-64 rbp / return-address slots of the walk: P0+56 = x29, P0+72 = x30.
    (let ((words (let (a) (dolist (p (plist-get decoded :stp))
                            (push (cons (nth 0 p) (nth 2 p)) a)
                            (push (cons (nth 1 p) (1+ (nth 2 p))) a)) a)))
      (should (= 7 (cdr (assq 29 words))))
      (should (= 9 (cdr (assq 30 words)))))
    ;; Negative controls: the old stub (no spill) and a stub missing the x27/x28 pair fail.
    (should-not (nelisp-arm64-range-test--frame-ok
                 (list :stp nil :ldp nil :p0-sp t)))
    (should-not (nelisp-arm64-range-test--frame-ok
                 (list :stp (butlast (plist-get decoded :stp))
                       :ldp (plist-get decoded :ldp) :p0-sp t)))))

;;; Source boot clears the sticky JIT flag so the new loop's gate can open

(defun nelisp-arm64-range-test--clears-jit-flag-p (forms)
  "Non-nil when FORMS clear bit 2 of CTX+112 after the prelude evaluation."
  (let ((text (format "%S" forms)))
    (and (string-match "nl_eval_source_all" text)
         (string-match "(ptr-write-u64 ctx 112 (logand (ptr-read-u64 ctx 112) -5))" text
                       (match-end 0)))))

(ert-deftest nelisp-arm64-source-boot-clears-jit-flag ()
  (let ((forms (nelisp-standalone--reader-repl-prelude-forms
                'fbuf 'src 'cursor 'result 'pool 'out 'ctx 'builtin)))
    (should (nelisp-arm64-range-test--clears-jit-flag-p forms))
    ;; Negative control: the same forms without the clearing form.
    (should-not (nelisp-arm64-range-test--clears-jit-flag-p
                 (cl-remove-if (lambda (x) (and (consp x) (eq (car x) 'ptr-write-u64) (equal (nth 2 x) 112)))
                               (cl-labels ((strip (x) (if (consp x) (mapcar #'strip (cl-remove-if (lambda (y) (and (consp y) (eq (car y) 'ptr-write-u64) (equal (nth 2 y) 112) (eq (nth 1 y) 'ctx))) x)) x)))
                                 (strip forms))
                               )))))

(provide 'nelisp-arm64-branch-range-test)
;;; nelisp-arm64-branch-range-test.el ends here
