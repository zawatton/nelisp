;;; nelisp-asm-arm64-gas-test.el --- AArch64 encoder against GNU as  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 zawatton

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; The expected words here come from the GNU assembler, never from this file.
;; Each case pairs one emitter call with the assembly text of the instruction
;; that its docstring names.  All texts go through `as' once and `.text' is
;; compared word by word.  Every emitter must have at least one case:
;; `nelisp-asm-arm64-gas-covers-every-emitter' fails when a new one has none.
;;
;; Without an AArch64 `as' the comparison skips; see nelisp-arm64-test-support.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'nelisp-asm-arm64)
(require 'nelisp-arm64-test-support
         (expand-file-name "nelisp-arm64-test-support"
                           (file-name-directory
                            (or load-file-name buffer-file-name))))

(defconst nelisp-asm-arm64-gas-test--gpr
  (append (cl-loop for i to 30 collect (intern (format "x%d" i))) '(xzr))
  "Registers valid where encoding 31 means the zero register.")

(defconst nelisp-asm-arm64-gas-test--gpr-sp
  (append (cl-loop for i to 30 collect (intern (format "x%d" i))) '(sp))
  "Registers valid where encoding 31 means the stack pointer.")

(defconst nelisp-asm-arm64-gas-test--fpr
  (cl-loop for i to 31 collect (intern (format "d%d" i))))

(defconst nelisp-asm-arm64-gas-test--conds
  '(eq ne hs cs lo cc mi pl vs vc hi ls ge lt gt le))

(defun nelisp-asm-arm64-gas-test--w (reg)
  "Return the 32-bit name of REG."
  (if (eq reg 'xzr) "wzr" (concat "w" (substring (symbol-name reg) 1))))

(defun nelisp-asm-arm64-gas-test--sweep (kinds)
  "Return register tuples for KINDS, a list of register lists.
Every register appears in every position; the other positions hold registers
that differ from it, so swapped fields can't cancel out."
  (cl-loop for pos below (length kinds) append
           (cl-loop for reg in (nth pos kinds) for n from 0 collect
                    (cl-loop for kind in kinds for i from 0 collect
                             (if (= i pos) reg
                               (nth (mod (+ (* 7 (1+ i)) (* 3 n) 1) 31)
                                    kind))))))

(defun nelisp-asm-arm64-gas-test--emitter (name)
  "Return the emitter symbol for NAME."
  (intern (concat "nelisp-asm-arm64-" (symbol-name name))))

(defun nelisp-asm-arm64-gas-test--register-cases ()
  "Return (TEXT EMITTER ARG...) cases that differ in registers only."
  (let ((g nelisp-asm-arm64-gas-test--gpr)
        (s nelisp-asm-arm64-gas-test--gpr-sp)
        (d nelisp-asm-arm64-gas-test--fpr)
        (out nil))
    (cl-loop
     for (emitter kinds . format) in
     `((add-reg-reg (,g ,g ,g) . "add %s, %s, %s")
       (sub-reg-reg (,g ,g ,g) . "sub %s, %s, %s")
       (mul-reg-reg (,g ,g ,g) . "mul %s, %s, %s")
       (sdiv-reg-reg (,g ,g ,g) . "sdiv %s, %s, %s")
       (msub-reg-reg (,g ,g ,g ,g) . "msub %s, %s, %s, %s")
       (and-reg-reg (,g ,g ,g) . "and %s, %s, %s")
       (orr-reg-reg (,g ,g ,g) . "orr %s, %s, %s")
       (eor-reg-reg (,g ,g ,g) . "eor %s, %s, %s")
       (lslv (,g ,g ,g) . "lslv %s, %s, %s")
       (lsrv (,g ,g ,g) . "lsrv %s, %s, %s")
       (asrv (,g ,g ,g) . "asrv %s, %s, %s")
       (cmp-reg-reg (,g ,g) . "cmp %s, %s")
       (mov-reg-reg (,g ,g) . "mov %s, %s")
       (ret (,g) . "ret %s")
       (blr (,g) . "blr %s")
       (str-pre-sp-16 (,g) . "str %s, [sp, #-16]!")
       (ldr-post-sp-16 (,g) . "ldr %s, [sp], #16")
       (ldr-reg-reg (,g ,s ,g) . "ldr %s, [%s, %s]")
       (str-reg-reg (,g ,s ,g) . "str %s, [%s, %s]")
       (ldrb-reg-reg (,g ,s ,g) w . "ldrb %s, [%s, %s]")
       (strb-reg-reg (,g ,s ,g) w . "strb %s, [%s, %s]")
       (ldrh-reg-reg (,g ,s ,g) w . "ldrh %s, [%s, %s]")
       (strh-reg-reg (,g ,s ,g) w . "strh %s, [%s, %s]")
       (ldrw-reg-reg (,g ,s ,g) w . "ldr %s, [%s, %s]")
       (strw-reg-reg (,g ,s ,g) w . "str %s, [%s, %s]")
       (ldaddal (,g ,g ,s) . "ldaddal %s, %s, [%s]")
       (casal (,g ,g ,s) . "casal %s, %s, [%s]")
       (ldaxr (,g ,s) . "ldaxr %s, [%s]")
       (dc-cvau (,g) . "dc cvau, %s")
       (ic-ivau (,g) . "ic ivau, %s")
       (fadd-reg-reg (,d ,d ,d) . "fadd %s, %s, %s")
       (fsub-reg-reg (,d ,d ,d) . "fsub %s, %s, %s")
       (fmul-reg-reg (,d ,d ,d) . "fmul %s, %s, %s")
       (fdiv-reg-reg (,d ,d ,d) . "fdiv %s, %s, %s")
       (fabs-reg-reg (,d ,d) . "fabs %s, %s")
       (fcmp-reg-reg (,d ,d) . "fcmp %s, %s")
       (fmov-d-from-x (,d ,g) . "fmov %s, %s")
       (fmov-x-from-d (,g ,d) . "fmov %s, %s")
       (scvtf-d-from-x (,d ,g) . "scvtf %s, %s")
       (fcvtzs-x-from-d (,g ,d) . "fcvtzs %s, %s"))
     do (dolist (regs (nelisp-asm-arm64-gas-test--sweep kinds))
          (let* ((narrow (consp format))
                 (text (if narrow (cdr format) format)))
            (push (cons (apply #'format text
                               (if narrow
                                   (cons (nelisp-asm-arm64-gas-test--w
                                          (car regs))
                                         (cdr regs))
                                 regs))
                        (cons emitter regs))
                  out))))
    ;; MOV between SP and a general register is an ADD, not an ORR.
    (dolist (reg nelisp-asm-arm64-gas-test--gpr-sp)
      (push (list (format "mov %s, sp" reg) 'mov-reg-reg reg 'sp) out)
      (push (list (format "mov sp, %s" reg) 'mov-reg-reg 'sp reg) out))
    (nreverse out)))

(defun nelisp-asm-arm64-gas-test--immediate-cases ()
  "Return (TEXT EMITTER ARG...) cases with immediates and conditions."
  (let ((out nil)
        (g nelisp-asm-arm64-gas-test--gpr)
        (s nelisp-asm-arm64-gas-test--gpr-sp)
        (d nelisp-asm-arm64-gas-test--fpr))
    (cl-flet ((add (text &rest call) (push (cons text call) out))
              (sweep (&rest kinds) (nelisp-asm-arm64-gas-test--sweep kinds)))
      (add "nop" 'nop)
      (add "ret" 'ret)
      (add "dmb ish" 'dmb-ish)
      (add "dsb ish" 'dsb-ish)
      (add "isb" 'isb)
      ;; The status register may not be one of the others.
      (dolist (regs (sweep g g s))
        (unless (or (eq (car regs) (nth 1 regs)) (eq (car regs) (nth 2 regs)))
          (add (format "stlxr %s, %s, [%s]"
                       (nelisp-asm-arm64-gas-test--w (car regs))
                       (nth 1 regs) (nth 2 regs))
               'stlxr (car regs) (nth 1 regs) (nth 2 regs))))
      (dolist (words '(0 1 -1 3 -4 #x15555 -262144 262143))
        (dolist (cc nelisp-asm-arm64-gas-test--conds)
          (add (format "b.%s . + (%d)" cc (* 4 words)) 'b-cond-rel cc words))
        (dolist (reg g)
          (add (format "cbnz %s, . + (%d)" (nelisp-asm-arm64-gas-test--w reg)
                       (* 4 words))
               'cbnz-w-rel reg words)))
      (dolist (imm '(0 1 #x55aa #x8000 #xffff))
        (add (format "svc #%d" imm) 'svc imm)
        (add (format "brk #%d" imm) 'brk imm)
        (dolist (reg g)
          (add (format "movz %s, #%d" reg imm) 'mov-imm-z reg imm)
          (dolist (lsl '(0 16 32 48))
            (add (format "movk %s, #%d, lsl #%d" reg imm lsl)
                 'mov-imm-k reg imm lsl))))
      ;; The accessor `adr-far' words hold ADD/SUB with LSL #12 as well.
      (dolist (imm '(0 1 #x555 #xaaa #x800 #xfff))
        (dolist (regs (sweep s s))
          (add (format "add %s, %s, #%d" (car regs) (cadr regs) imm)
               'add-imm (car regs) (cadr regs) imm)
          (add (format "sub %s, %s, #%d" (car regs) (cadr regs) imm)
               'sub-imm (car regs) (cadr regs) imm)
          (dolist (shift '(0 12))
            (dolist (sub '(nil t))
              (add (format "%s %s, %s, #%d, lsl #%d" (if sub "sub" "add")
                           (car regs) (cadr regs) imm shift)
                   'address-add-imm sub (car regs) (cadr regs) imm shift))))
        (dolist (reg s)
          (add (format "cmp %s, #%d" reg imm) 'cmp-imm reg imm)))
      (dolist (regs (sweep g g g))
        (dolist (shift '(0 1 2 3))
          (add (format "add %s, %s, %s, lsl #%d"
                       (nth 0 regs) (nth 1 regs) (nth 2 regs) shift)
               'add-reg-shift (nth 0 regs) (nth 1 regs) (nth 2 regs) shift)))
      (dolist (cc nelisp-asm-arm64-gas-test--conds)
        (dolist (reg g)
          (add (format "cset %s, %s" reg cc) 'cset reg cc))
        (dolist (regs (sweep g g g))
          (add (format "csneg %s, %s, %s, %s"
                       (nth 0 regs) (nth 1 regs) (nth 2 regs) cc)
               'csneg (nth 0 regs) (nth 1 regs) (nth 2 regs) cc)))
      (dolist (regs (sweep g s))
        (dolist (imm '(0 8 #x5550 #x2aa8 32760))
          (add (format "ldr %s, [%s, #%d]" (car regs) (cadr regs) imm)
               'ldr-imm (car regs) (cadr regs) imm)
          (add (format "str %s, [%s, #%d]" (car regs) (cadr regs) imm)
               'str-imm (car regs) (cadr regs) imm))
        (dolist (imm '(0 1 #x555 #xaaa 4095))
          (add (format "ldrb %s, [%s, #%d]"
                       (nelisp-asm-arm64-gas-test--w (car regs))
                       (cadr regs) imm)
               'ldrb-imm (car regs) (cadr regs) imm)
          (add (format "strb %s, [%s, #%d]"
                       (nelisp-asm-arm64-gas-test--w (car regs))
                       (cadr regs) imm)
               'strb-imm (car regs) (cadr regs) imm)))
      (dolist (regs (sweep d s))
        (dolist (imm '(-256 -1 0 1 #x55 #xaa 255))
          (add (format "stur %s, [%s, #%d]" (car regs) (cadr regs) imm)
               'stur-d-base-disp (car regs) (cadr regs) imm)
          (add (format "ldur %s, [%s, #%d]" (car regs) (cadr regs) imm)
               'ldur-d-base-disp (car regs) (cadr regs) imm)))
      (dolist (width '(1 2 4 8))
        (dolist (store '(nil t))
          (let ((op (concat (if store "str" "ldr")
                            (pcase width (1 "b") (2 "h") (_ ""))))
                (scale (cl-position width '(1 2 4 8))))
            (cl-flet ((rt (reg) (if (= width 8) reg
                                  (nelisp-asm-arm64-gas-test--w reg))))
              (dolist (regs (sweep g s g))
                (pcase-let ((`(,rt ,rn ,rm) regs))
                  (add (format "%s %s, [%s, %s]" op (rt rt) rn rm)
                       'address-memory store width rt rn rm 0)
                  ;; For bytes a shift of zero means the unshifted form.
                  (unless (= width 1)
                    (add (format "%s %s, [%s, %s, lsl #%d]"
                                 op (rt rt) rn rm scale)
                         'address-memory store width rt rn rm scale))))
              (dolist (disp (list 0 width (* width #x555) (* width #xaaa)
                                  (* width 4095) -256 -1 -8 1 255))
                ;; Offsets with a scaled form are LDR/STR, others LDUR/STUR.
                (let ((op (if (and (>= disp 0) (zerop (mod disp width))) op
                            (concat (if store "stu" "ldu")
                                    (substring op 2)))))
                  (dolist (regs (sweep g s))
                    (add (format "%s %s, [%s, #%d]"
                                 op (rt (car regs)) (cadr regs) disp)
                         'address-memory store width (car regs) (cadr regs)
                         nil nil disp)))))))))
    (nreverse out)))

(defun nelisp-asm-arm64-gas-test--assemble (lines)
  "Assemble LINES with GNU as and return `.text' as a unibyte string."
  (let* ((as (nelisp-arm64-test-need (nelisp-arm64-test-tool "as")
                                     "AArch64 GNU assembler"))
         (objcopy (nelisp-arm64-test-tool "objcopy"))
         (dir (make-temp-file "nelisp-arm64-gas" t))
         (src (expand-file-name "t.s" dir))
         (obj (expand-file-name "t.o" dir))
         (bin (expand-file-name "t.bin" dir)))
    (unwind-protect
        (progn
          (with-temp-file src
            (dolist (line lines) (insert line "\n")))
          (with-temp-buffer
            (unless (zerop (call-process as nil t nil "-march=armv8.1-a"
                                         "-o" obj src))
              (ert-fail (buffer-string)))
            (unless (zerop (call-process objcopy nil t nil "-O" "binary"
                                         "-j" ".text" obj bin))
              (ert-fail (buffer-string))))
          (with-temp-buffer
            (set-buffer-multibyte nil)
            (insert-file-contents-literally bin)
            (buffer-string)))
      (delete-directory dir t))))

(defun nelisp-asm-arm64-gas-test--word (bytes at)
  "Return the little-endian word of BYTES at offset AT."
  (logior (aref bytes at) (ash (aref bytes (+ at 1)) 8)
          (ash (aref bytes (+ at 2)) 16) (ash (aref bytes (+ at 3)) 24)))

(defun nelisp-asm-arm64-gas-test--compare (cases)
  "Fail with the first differences between CASES and GNU as."
  (let* ((gnu (nelisp-asm-arm64-gas-test--assemble (mapcar #'car cases)))
         (buf (nelisp-asm-arm64-make-buffer))
         (bad nil) (count 0) (at 0) ours)
    (dolist (case cases)
      (apply (nelisp-asm-arm64-gas-test--emitter (cadr case)) buf (cddr case)))
    (setq ours (nelisp-asm-arm64-buffer-bytes buf))
    (should (= (length ours) (length gnu) (* 4 (length cases))))
    (dolist (case cases)
      (let ((a (nelisp-asm-arm64-gas-test--word ours at))
            (b (nelisp-asm-arm64-gas-test--word gnu at)))
        (unless (= a b)
          (setq count (1+ count))
          (when (< count 10)
            (push (list (car case) (format "ours %08x gnu %08x" a b)) bad))))
      (setq at (+ at 4)))
    (message "nelisp-asm-arm64-gas: %d instructions compared, %d differ"
             (length cases) count)
    (should-not (nreverse bad))))

(ert-deftest nelisp-asm-arm64-gas-register-forms ()
  "Every register field of every emitter matches GNU as."
  (nelisp-asm-arm64-gas-test--compare
   (nelisp-asm-arm64-gas-test--register-cases)))

(ert-deftest nelisp-asm-arm64-gas-immediate-forms ()
  "Immediates, shifts, conditions and offsets match GNU as."
  (nelisp-asm-arm64-gas-test--compare
   (nelisp-asm-arm64-gas-test--immediate-cases)))

(ert-deftest nelisp-asm-arm64-gas-branches-and-labels ()
  "Branches and addresses, both directions, match GNU as.
`b-cond' is the two-word long form, and `adr-far' is ADR plus two page
additions, which `as' is given spelled out."
  (let* ((buf (nelisp-asm-arm64-make-buffer))
         (lines nil))
    (cl-flet ((line (text) (push text lines)))
      (dolist (label '(back ahead))
        (when (eq label 'back)
          (nelisp-asm-arm64-define-label buf 'back)
          (line "back:"))
        (dolist (op '(b bl adr))
          (pcase op
            ('b (nelisp-asm-arm64-b buf label) (line (format "b %s" label)))
            ('bl (nelisp-asm-arm64-bl buf label) (line (format "bl %s" label)))
            ('adr (dolist (reg nelisp-asm-arm64-gas-test--gpr)
                    (nelisp-asm-arm64-adr buf reg label)
                    (line (format "adr %s, %s" reg label))))))
        (dolist (cc nelisp-asm-arm64-gas-test--conds)
          (nelisp-asm-arm64-b-cond buf cc label)
          (line (format "b.%s 1f\n b %s\n1:"
                        (pcase cc ('eq 'ne) ('ne 'eq) ('hs 'lo) ('cs 'cc)
                               ('lo 'hs) ('cc 'cs) ('mi 'pl) ('pl 'mi)
                               ('vs 'vc) ('vc 'vs) ('hi 'ls) ('ls 'hi)
                               ('ge 'lt) ('lt 'ge) ('gt 'le) ('le 'gt))
                        label)))
        ;; Filler moves the labels over the 12-bit edge.
        (dotimes (_ 1500)
          (nelisp-asm-arm64-nop buf))
        (line ".rept 1500\n nop\n .endr"))
      (nelisp-asm-arm64-define-label buf 'ahead)
      (line "ahead:")
      (nelisp-asm-arm64-nop buf)
      (line "nop"))
    (nelisp-asm-arm64-resolve-fixups buf)
    (should (equal (nelisp-asm-arm64-buffer-bytes buf)
                   (nelisp-asm-arm64-gas-test--assemble (nreverse lines))))))

(ert-deftest nelisp-asm-arm64-gas-mov-imm64-value ()
  "`mov-imm64' loads the value, judged from GNU's encoding of the chain."
  (let ((buf (nelisp-asm-arm64-make-buffer)) (lines nil))
    (dolist (value (list 0 1 #xffff #x10000 #x12345678 #x8000000000000000
                         #x0000ffff00000000 #x123456789abcdef0 -1 -2
                         most-negative-fixnum most-positive-fixnum))
      (nelisp-asm-arm64-mov-imm64 buf 'x7 value)
      (let ((first t))
        (dolist (lsl '(0 16 32 48))
          (let ((part (logand (ash (logand value #xffffffffffffffff) (- lsl))
                              #xffff)))
            (unless (zerop part)
              (push (format "%s x7, #%d, lsl #%d"
                            (if first "movz" "movk") part lsl)
                    lines)
              (setq first nil))))
        (when first (push "movz x7, #0" lines))))
    (should (equal (nelisp-asm-arm64-buffer-bytes buf)
                   (nelisp-asm-arm64-gas-test--assemble (nreverse lines))))))

(ert-deftest nelisp-asm-arm64-gas-covers-every-emitter ()
  "Every public function of the encoder is compared here or listed as no emitter.
Reads the source, so it runs without an assembler too."
  (let ((covered
         (append
          '(make-buffer buffer-bytes buffer-pos buffer-labels buffer-fixups
            buffer-relocs define-label emit-fixup emit-reloc resolve-fixups
            externalize-dangling-bl26 benchmark-emit patch-adr-far
            ;; Compared in the branch and constant tests above.
            b bl b-cond adr mov-imm64
            ;; Relocated words, compared after linking in
            ;; test/nelisp-arm64-linux-exec-test.el.
            adrp add-abs-lo12-nc adr-far)
          (mapcar #'cadr (nelisp-asm-arm64-gas-test--register-cases))
          (mapcar #'cadr (nelisp-asm-arm64-gas-test--immediate-cases))))
        (missing nil) (seen 0))
    (with-temp-buffer
      (insert-file-contents (locate-library "nelisp-asm-arm64.el"))
      (while (re-search-forward
              "^(defun nelisp-asm-arm64-\\([a-z0-9][^ ]*\\)" nil t)
        (setq seen (1+ seen))
        (unless (memq (intern (match-string 1)) covered)
          (push (match-string 1) missing))))
    (should (> seen 60))
    (should-not missing)))

(ert-deftest nelisp-asm-arm64-register-31-is-never-guessed ()
  "SP where the field means XZR, and XZR where it means SP, are errors.
Both have encoding 31, so without the check the word is valid and wrong.
GNU as refuses the same operands or picks another instruction."
  (dolist (call '((add-reg-reg x0 sp x1) (add-reg-reg sp x0 x1)
                  (sub-reg-reg x0 x1 sp) (mul-reg-reg sp x0 x1)
                  (and-reg-reg x0 sp x1) (cmp-reg-reg sp x0)
                  (add-reg-shift x0 sp x1 0) (mov-imm-z sp 1)
                  (mov-imm64 sp 1) (cset sp eq) (csneg x0 sp x1 eq)
                  (lslv x0 sp x1) (ret sp) (blr sp) (str-pre-sp-16 sp)
                  (ldr-post-sp-16 sp) (adr sp there)
                  (fmov-x-from-d sp d0) (fmov-d-from-x d0 sp)
                  (ldr-imm sp x0 0) (ldr-imm x0 xzr 0) (str-imm x0 xzr 0)
                  (ldrb-imm x0 xzr 0) (ldr-reg-reg x0 xzr x1)
                  (ldr-reg-reg x0 x1 sp) (strw-reg-reg x0 xzr x1)
                  (ldaddal x0 x1 xzr) (casal sp x1 x2)
                  (ldaxr x0 xzr) (ldaxr sp x0) (stlxr sp x0 x1)
                  (stlxr x0 x1 xzr) (stlxr x1 x1 x2) (stlxr x2 x1 x2)
                  (cbnz-w-rel sp 1) (cbnz-w-rel x0 262144)
                  (b-cond-rel eq -262145) (dc-cvau sp) (ic-ivau sp)
                  (address-memory nil 8 x0 xzr nil nil 0)
                  (address-memory nil 8 x0 x1 sp 0)
                  (address-add-imm nil x0 xzr 0 0)
                  (stur-d-base-disp d0 xzr 0)
                  (add-imm x0 xzr 1) (sub-imm xzr x0 1) (cmp-imm xzr 1)
                  (mov-reg-reg sp xzr)
                  ;; AL has no inverse: NV also means always.
                  (cset x0 al)))
    (let ((buf (nelisp-asm-arm64-make-buffer)))
      (ert-info ((format "%S" call))
        (should-error (apply (nelisp-asm-arm64-gas-test--emitter (car call))
                             buf (cdr call))
                      :type 'nelisp-asm-arm64-error)))))

(ert-deftest nelisp-asm-arm64-b-cond-always-branches ()
  "`b-cond' on AL is a plain branch: its inverse NV would skip the branch."
  (let ((buf (nelisp-asm-arm64-make-buffer)))
    (nelisp-asm-arm64-define-label buf 'self)
    (nelisp-asm-arm64-b-cond buf 'al 'self)
    (nelisp-asm-arm64-resolve-fixups buf)
    (should (equal (nelisp-asm-arm64-buffer-bytes buf)
                   (nelisp-asm-arm64-gas-test--assemble '("b ."))))))

(provide 'nelisp-asm-arm64-gas-test)

;;; nelisp-asm-arm64-gas-test.el ends here
