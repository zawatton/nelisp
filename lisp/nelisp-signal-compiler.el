;;; nelisp-signal-compiler.el --- Closed signal-safe native entry -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

(require 'cl-lib)
(require 'nelisp-aot-compiler)
(require 'nelisp-asm-x86_64)
(require 'nelisp-asm-arm64)
(require 'nelisp-x86-64-decode)

(defun nelisp-signal-compiler--local-p (name)
  (and (symbolp name) name (not (eq name t)) (not (keywordp name))
       (not (string-prefix-p "&" (symbol-name name)))))

(defun nelisp-signal-compiler--check (form locals)
  "Reject everything outside the closed raw integer subset in FORM.
LOCALS is the lexical scope.  No macro expansion or general Lisp call is legal."
  (cond
   ((integerp form)
    (unless (<= (- (ash 1 63)) form (1- (ash 1 63)))
      (error "Signal integer outside i64: %S" form)))
   ((symbolp form)
    (unless (memq form locals) (error "Signal unbound local: %S" form)))
   ((not (proper-list-p form)) (error "Signal malformed form: %S" form))
   ((eq (car form) 'let*)
    (unless (and (= (length form) 3) (proper-list-p (nth 1 form)))
      (error "Signal malformed let*"))
    (let ((scope locals))
      (dolist (binding (nth 1 form))
        (unless (and (proper-list-p binding) (= (length binding) 2)
                     (nelisp-signal-compiler--local-p (car binding)))
          (error "Signal malformed binding: %S" binding))
        (nelisp-signal-compiler--check (cadr binding) scope)
        (push (car binding) scope))
      (nelisp-signal-compiler--check (nth 2 form) scope)))
   ((eq (car form) 'setq)
    (unless (and (= (length form) 3) (memq (nth 1 form) locals))
      (error "Signal assignment must name a local"))
    (nelisp-signal-compiler--check (nth 2 form) locals))
   (t
    (let* ((op (car form)) (args (cdr form))
           (arity (cdr (assq op '((if . 3) (+ . 2) (- . 2) (* . 2)
                                 (logand . 2) (logior . 2) (shl . 2) (sar . 2)
                                 (= . 2) (< . 2) (>= . 2)
                                 (ptr-read-u64 . 2) (ptr-read-u32 . 2)
                                 (ptr-write-u64 . 3) (atomic-or-u64 . 2) (atomic-fetch-add . 2)
                                 (unprotect-bitmap-range . 3))))))
      (cond
       ((eq op 'seq) (unless args (error "Empty signal seq")))
       ((eq op 'syscall-direct)
        ;; mmap, allocators, Lisp gateways and arbitrary syscalls are forbidden.
        (unless (and (= (length args) 7)
                     (memq (car args) '(10 13 14 39 186 231 234)))
          (error "Signal syscall outside allowlist: %S" form)))
       ((not (and arity (= (length args) arity)))
        (error "Signal form outside allowlist: %S" op)))
      (dolist (arg args) (nelisp-signal-compiler--check arg locals))))))

(defun nelisp-signal-scan-bytes (bytes)
  "Decode BYTES and reject calls, indirect jumps and RIP-relative memory.
Return the nonzero instruction count. Unknown/truncated instructions fail
closed. Direct branches must target an instruction within the byte slice."
  (let ((pos 0) (end (length bytes)) (starts nil) (targets nil) (count 0))
    (when (= end 0) (error "Empty signal entry"))
    (while (< pos end)
      (let* ((insn (nelisp-x86-64-decode-insn bytes pos end pos))
             (p pos) (opcode nil) (entry nil))
        (push pos starts)
        (when (or (eq (aref insn 2) 'call)
                  (and (eq (aref insn 2) 'jump) (eq (aref insn 3) 'indirect)))
          (error "Signal forbidden control flow at %d" pos))
        (when (eq (aref insn 2) 'jump) (push (aref insn 6) targets))
        ;; The decoder owns instruction lengths. Inspect its opcode descriptor
        ;; for the ModRM location, rather than searching arbitrary byte values.
        (while (aref nelisp-x86-64-decode--prefix-table (aref bytes p))
          (when (= (aref bytes p) #x67) (error "Signal address-size override"))
          (setq p (1+ p)))
        (when (= (logand (aref bytes p) #xf0) #x40) (setq p (1+ p)))
        (setq opcode (aref bytes p) p (1+ p))
        (if (= opcode #x0f)
            (progn
              (setq opcode (aref bytes p) p (1+ p))
              (if (memq opcode '(#x38 #x3a))
                  (setq entry 1 p (1+ p))
                (setq entry (aref nelisp-x86-64-decode--map2 opcode))))
          (setq entry (aref nelisp-x86-64-decode--map1 opcode)))
        (when (and (= (logand entry 1) 1) (= (logand (aref bytes p) #xc7) 5))
          (error "Signal RIP-relative operand at %d" pos))
        (setq count (1+ count) pos (+ pos (aref insn 0)))))
    (dolist (target targets)
      (unless (memq target starts) (error "Signal branch outside instruction slice: %S" target)))
    count))

(defun nelisp-signal-scan-bytes-arm64 (bytes)
  "Reject calls, indirect jumps and PC-relative data in the AArch64 BYTES.
Return the instruction count.  Direct branches must stay inside the slice, and
the only register branch is the RET that ends the entry."
  (let ((n (/ (length bytes) 4)))
    (when (or (= n 0) (/= (% (length bytes) 4) 0)) (error "Truncated signal entry"))
    (dotimes (i n)
      (let* ((word (logior (aref bytes (* 4 i)) (ash (aref bytes (+ (* 4 i) 1)) 8)
                           (ash (aref bytes (+ (* 4 i) 2)) 16)
                           (ash (aref bytes (+ (* 4 i) 3)) 24)))
             (top6 (ash word -26))
             (distance
              (lambda (shift bits)
                (let ((v (logand (ash word (- shift)) (1- (ash 1 bits)))))
                  (if (>= v (ash 1 (1- bits))) (- v (ash 1 bits)) v))))
             (jump (cond
                    ((= top6 #x05) (funcall distance 0 26))                  ; B
                    ((= (logand word #xff000010) #x54000000)                 ; B.cond
                     (funcall distance 5 19))
                    ((= (logand word #x7e000000) #x34000000)                 ; CBZ/CBNZ
                     (funcall distance 5 19))
                    ((= (logand word #x7e000000) #x36000000)                 ; TBZ/TBNZ
                     (funcall distance 5 14)))))
        (cond
         ((= top6 #x25) (error "Signal forbidden call at %d" (* 4 i)))       ; BL
         ((= (logand word #xfe000000) #xd6000000)                            ; BR/BLR/RET
          (unless (and (= word #xd65f03c0) (= i (1- n)))
            (error "Signal forbidden control flow at %d" (* 4 i))))
         ((or (= (logand word #x1f000000) #x10000000)                        ; ADR/ADRP
              (= (logand word #x3b000000) #x18000000))                       ; LDR literal
          (error "Signal PC-relative operand at %d" (* 4 i)))
         ((and jump (not (<= 0 (+ i jump) (1- n))))
          (error "Signal branch outside instruction slice: %S" (+ i jump))))))
    n))

(defconst nelisp-signal-compiler--arm64-syscalls
  '((10 . 226) (13 . 134) (14 . 135) (39 . 172) (186 . 178) (231 . 94) (234 . 131))
  "The allowed system calls of a handler: x86-64 number, arm64 number.
All seven take the same arguments on both.")

(defun nelisp-signal-compiler--arm64-numbers (form)
  "Return FORM, a checked and lowered body, with arm64 system call numbers."
  (cond ((not (consp form)) form)
        ((eq (car form) 'syscall-direct)
         `(syscall-direct ,(cdr (assq (cadr form) nelisp-signal-compiler--arm64-syscalls))
                          ,@(mapcar #'nelisp-signal-compiler--arm64-numbers (cddr form))))
        (t (mapcar #'nelisp-signal-compiler--arm64-numbers form))))

(defun nelisp-signal-compiler--lower (form)
  "Lower signal-only atomic OR and bounded ownership release to inline code.
No reader primitive or caller-supplied loop is admitted."
  (cond
   ((not (consp form)) form)
   ((eq (car form) 'atomic-or-u64)
    (let ((ptr (make-symbol "ptr")) (bits (make-symbol "bits"))
          (old (make-symbol "old")) (done (make-symbol "done")))
      `(let* ((,ptr ,(cadr form)) (,bits ,(caddr form)) (,old 0) (,done 0))
         (seq (while (= ,done 0)
                (seq (setq ,old (ptr-read-u64 ,ptr 0))
                     (setq ,done (atomic-compare-exchange ,ptr ,old (logior ,old ,bits))))) 0))))
   ((eq (car form) 'unprotect-bitmap-range)
    (let ((base (make-symbol "base")) (limit (make-symbol "limit"))
          (bits (make-symbol "bits")) (index (make-symbol "index"))
          (pages (make-symbol "pages")) (first (make-symbol "first"))
          (owned (make-symbol "owned")) (rc (make-symbol "rc")) (tmp (make-symbol "tmp")))
      `(let* ((,base ,(nth 1 form)) (,limit ,(nth 2 form)) (,bits ,(nth 3 form))
              (,index 0) (,pages (sar (- ,limit ,base) 12))
              (,first -1) (,owned 0) (,rc 0) (,tmp 0))
         (seq
          ;; The sentinel closes the final run. This loop is bounded by
          ;; the validated registered page count, not arbitrary handler input.
          (while (< ,index (+ ,pages 1))
            (seq
             (setq ,owned (if (= ,index ,pages) 0
                            (logand (ptr-read-u64 ,bits (* (sar ,index 6) 8))
                                    (shl 1 (logand ,index 63)))))
             (if (= ,owned 0)
                 (if (< ,first 0) 0
                   (seq (setq ,tmp (syscall-direct 10 (+ ,base (* ,first 4096))
                                                   (* (- ,index ,first) 4096) 3 0 0 0))
                        (if (< ,tmp 0) (setq ,rc ,tmp) 0) (setq ,first -1)))
               (if (< ,first 0) (setq ,first ,index) 0))
             (setq ,index (+ ,index 1)))) ,rc))))
   (t (mapcar #'nelisp-signal-compiler--lower form))))

(defun nelisp-signal-compile (params body &optional arch)
  "Compile a closed BODY to a SysV x86-64 integer leaf entry.
ARCH `aarch64' asks for an AArch64 Linux one instead; BODY still names system
calls by their x86-64 numbers.  PARAMS names up to six raw i64 arguments.  Compilation is a host operation;
none of its allocations occur in the emitted handler.  No reader native added."
  (unless (and (proper-list-p params) (<= (length params) 6)
               (cl-every #'nelisp-signal-compiler--local-p params)
               (= (length params) (length (delete-dups (copy-sequence params)))))
    (error "Invalid signal parameters"))
  (nelisp-signal-compiler--check body params)
  (let* ((nelisp-aot-compiler--runtime-entry-params nil)
         (arm (eq arch 'aarch64))
         (lowered (nelisp-signal-compiler--lower body))
         (unit (nelisp-aot-compile-to-link-unit
                `(defun nl_signal_entry ,params
                   ,(if arm (nelisp-signal-compiler--arm64-numbers lowered) lowered))
                :arch (if arm 'aarch64 'x86_64) :format 'elf))
         (definition (car (plist-get unit :defuns))))
    ;; Metadata rodata is not referenced by text. No relocation/import or writable
    ;; data is permitted, even if a future general compiler starts adding one.
    (when (or (plist-get unit :relocs) (plist-get unit :extern-symbols)
              (> (length (plist-get unit :data)) 0)
              (> (or (plist-get unit :bss-size) 0) 0)
              (/= (length (plist-get unit :defuns)) 1))
      (error "Signal entry is not a closed leaf unit"))
    (let ((bytes (substring (plist-get unit :text) (plist-get definition :offset)
                            (+ (plist-get definition :offset) (plist-get definition :size)))))
      (if arm (nelisp-signal-scan-bytes-arm64 bytes) (nelisp-signal-scan-bytes bytes))
      bytes)))

(defun nelisp-signal-restorer-bytes (&optional arch)
  "Emit a naked Linux x86-64 rt_sigreturn; no function emitter/prologue.
ARCH `aarch64' asks for the AArch64 one.  That kernel uses the restorer of an
action with SA_RESTORER too, and its own trampoline without."
  (if (eq arch 'aarch64)
      (let ((buf (nelisp-asm-arm64-make-buffer)))
        (nelisp-asm-arm64-mov-imm-z buf 'x8 139)
        (nelisp-asm-arm64-svc buf 0)
        (nelisp-asm-arm64-buffer-bytes buf))
    (let ((buf (nelisp-asm-x86_64-make-buffer 'sysv)))
      ;; MOV EAX, imm32 (zero extends RAX), without a function prologue.
      (nelisp-asm-x86_64--append-bytes buf (unibyte-string #xb8 15 0 0 0))
      (nelisp-asm-x86_64-syscall buf)
      (nelisp-asm-x86_64-buffer-bytes buf))))

(provide 'nelisp-signal-compiler)
;;; nelisp-signal-compiler.el ends here
