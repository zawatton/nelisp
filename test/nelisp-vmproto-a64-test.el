;;; nelisp-vmproto-a64-test.el --- the arm64 form of the fast loop -*- lexical-binding: t; -*-

;; Copyright (C) 2026 zawatton

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; scripts/nelisp-vmproto.el writes the loop once, in x86-64 terms, and translates each instruction for
;; arm64.  The x86-64 processor is the specification of the translation: every instruction form the loop
;; uses is emitted for both machines, run on the same inputs (the arm64 one by qemu-aarch64), and the
;; registers, the memory and every condition a following jump may test are compared.

;;; Code:

(require 'ert)
(require 'cl-lib)
(let ((here (file-name-directory (or load-file-name buffer-file-name))))
  (require 'nelisp-arm64-test-support (expand-file-name "nelisp-arm64-test-support" here))
  (load (expand-file-name "../scripts/nelisp-vmproto.el" here) nil t t))

(defconst nelisp-vmproto-a64-test--regs '(0 1 2 6 7 8 9 10 11)
  "x86-64 numbers of the registers loaded before and stored after each case.")

(defconst nelisp-vmproto-a64-test--cases
  (let ((m '(M 14 24)) (mi '(M 14 -8 1 8)) cases)
    (cl-flet ((c (&rest form) (push form cases)))
      (dolist (rm (list 0 2 m))
        (dolist (opc '(#x01 #x09 #x21 #x29 #x31 #x39 #x85 #x89)) (c 'vmp--op t opc 6 rm))
        (dolist (digit '(0 1 4 5 6 7))
          (dolist (imm '(-128 -4 -1 0 1 3 4 7 8 127)) (c 'vmp--op t #x83 digit rm imm))
          (dolist (imm '(-32768 -5000 0 119 255 831 4095 4096 32768 131063 2097156 1464226381 #xffffffff))
            (c 'vmp--op t #x81 digit rm imm)))
        (c 'vmp-dec rm) (c 'vmp-stimm rm 7) (c 'vmp-stimm rm 0) (c 'vmp-stimm rm 1464226381)
        (c 'vmp-stimm rm #xffffffff)
        (dolist (imm '(1 3 7 64 128 255)) (c 'vmp-testi8 rm imm)))
      (dolist (rm '(0 2 8 11))
        (dolist (opc '(#x01 #x09 #x21 #x29 #x31 #x39 #x85)) (c 'vmp--op nil opc 1 rm))
        (dolist (imm '(1 3 6 7 63 127)) (c 'vmp-andi32 rm imm))
        (c 'vmp--op nil #x83 7 rm 2) (c 'vmp--op nil #x83 6 rm 1)
        (dolist (imm '(255 772 831 2097156)) (c 'vmp-and32i32 rm imm))
        (dolist (k '(1 2 3 7 8 9 10 16 17 63)) (c 'vmp-shli rm k) (c 'vmp-shri rm k) (c 'vmp-sari rm k))
        (c 'vmp--op t #xd3 4 rm nil) (c 'vmp--op t #xd3 7 rm nil) (c 'vmp-neg rm)
        (dolist (imm '(0 1 3 4096 #xFFFA #x7fffffff)) (c 'vmp-movi32 rm imm)))
      (dolist (disp '(-238 -92 -8 -3 -1 0 7 8 255 4095)) (c 'vmp-lea 0 (list 'M 6 disp)) (c 'vmp-lea32 9 (list 'M 6 disp)))
      (dolist (disp '(4096 65536 16777215 16777216 -4097)) (c 'vmp-lea 0 (list 'M 6 disp)))
      (dolist (disp '(0 -8 64)) (dolist (scale '(1 8)) (c 'vmp-lea 2 (list 'M 6 disp 7 scale)) (c 'vmp-lea 6 (list 'M 6 disp 7 scale))))
      ;; Memory operands: r14 is the middle of the scratch block, rcx a small index.
      (dolist (disp '(-256 -6 -5 -4 -2 0 1 10 18 20 26 34 250 255 256 260 2040 2041))
        (dolist (f '(vmp-mov-load vmp-mov-store vmp-movzx8 vmp-movzx16)) (c f 2 (list 'M 14 disp)))
        (c 'address 'vmp-lea 2 (list 'M 14 disp))
        (c 'vmp-cmpi (list 'M 14 disp) 3) (c 'vmp-cmpi32 (list 'M 14 disp) 32768)
        (c 'vmp-cmpb (list 'M 14 disp) 0) (c 'vmp-cmpb (list 'M 14 disp) 90) (c 'vmp-testi8 (list 'M 14 disp) 1))
      (dolist (mm (list mi '(M 14 0 1 8) '(M 14 0 1 1) '(M 14 82 1 1) '(M 14 2 1 8)))
        (c 'index 'vmp-mov-load 0 mm) (c 'index 'vmp-mov-store 9 mm) (c 'address 'vmp-lea 9 mm)
        (c 'index 'vmp-movzx8 0 mm) (c 'index 'vmp-cmpb mm 0) (c 'index 'vmp-addi mm 1) (c 'index 'vmp--op t #x83 5 mm 1))
      (dolist (cmov '(vmp-cmovl vmp-cmove vmp-cmovg vmp-cmovle vmp-cmovge))
        (c 'after '(vmp-cmp64 2 0) cmov 1 6) (c 'after '(vmp-cmpi 0 3) cmov 0 2)
        (c 'after '(vmp-subi 0 4) cmov 1 6))
      (c 'after '(vmp-movq-to-xmm 0 6) 'vmp-movq-from-xmm 2 0)
      (c 'after '(vmp-movq-to-xmm 1 9) 'vmp-movq-from-xmm 0 1)
      ;; Stack words, and the stack pointer moved by a register.
      (c 'stack '(vmp-st 4 8 6) 'vmp-ld 2 4 8) (c 'stack '(vmp-st 4 40 0) 'vmp-cmpi '(M 4 40) 3))
    (nreverse cases))
  "Instruction forms to compare: a call of an emitter, perhaps after a wrapper word.")

(defun nelisp-vmproto-a64-test--emit-case (case)
  "Emit the instructions of CASE."
  (pcase case
    (`(index . ,op) (vmp-andi 1 31) (apply (car op) (cdr op)))
    ;; An address of the state block: compare its distance from r14.
    (`(address ,op ,reg ,mm) (vmp-andi 1 31) (funcall op reg mm) (vmp-sub64 14 reg))
    (`(after ,first . ,op) (apply (car first) (cdr first)) (apply (car op) (cdr op)))
    (`(stack ,first . ,op) (vmp-subi 4 64) (apply (car first) (cdr first)) (apply (car op) (cdr op)))
    (_ (apply (car case) (cdr case)))))

(defun nelisp-vmproto-a64-test--function (case a64 conditions)
  "Return (TEXT . CONDITIONS) of a function of one argument, the state block, that runs CASE.
The nine registers are the words 0-8 of the block, r14 is its byte 512, and from byte 2816 on one
word for each of the CONDITIONS is set when that condition does not hold.  With A64 emit arm64 code and choose the conditions the flags allow."
  (let ((vmp--a64 a64) (vmp--win64 nil) (n 0))
    (setq vmp--vf 0 vmp--flags nil vmp--stubs nil vmp--bytes nil vmp--pos 0 vmp--labels nil vmp--fix nil vmp--relocs nil)
    (if a64 (vmp--a64-enter) (dolist (r '(3 5 12 13 14 15)) (vmp-push r)) (vmp-subi 4 8))
    (vmp-mov 15 7) (vmp-lea 14 '(M 15 512))
    (dolist (r nelisp-vmproto-a64-test--regs) (vmp-ld r 15 (* 8 n)) (cl-incf n))
    (nelisp-vmproto-a64-test--emit-case case)
    (when a64
      (setq conditions (pcase vmp--flags ('sub '(e ne l ge le g o b ae a)) ('add '(e ne l ge le g o))
                              ('logic '(e ne l ge le g)) ('zero '(e ne)))))
    (let ((flags vmp--flags) (k 0))
      (dolist (cc conditions)
        (setq vmp--flags flags)
        (vmp-jcc cc (intern (format "yes%d" k)))
        (vmp-sti 15 (+ 2816 (* 8 k)) 1)
        (vmp--label (intern (format "yes%d" k)))
        (cl-incf k)))
    (setq n 0)
    (when (eq (car case) 'stack) (vmp-addi 4 64))
    (dolist (r nelisp-vmproto-a64-test--regs) (vmp-st 15 (* 8 n) r) (cl-incf n))
    (if a64 (vmp--a64-leave) (vmp-addi 4 8) (dolist (r '(15 14 13 12 5 3)) (vmp-pop r)) (vmp--b #xc3))
    (while (/= 0 (mod vmp--pos 16)) (if a64 (vmp--d32 #xd503201f) (vmp--b #x90)))
    (let ((out (vconcat (nreverse vmp--bytes))))
      (if a64 (vmp--a64-link out)
        (dolist (f vmp--fix)
          (let ((rel (- (cdr (assq (cdr f) vmp--labels)) (car f) 4)))
            (dotimes (j 4) (aset out (+ (car f) j) (logand (ash rel (* -8 j)) 255))))))
      (cons out conditions))))

(defconst nelisp-vmproto-a64-test--driver "
#include <stdio.h>
#include <string.h>
typedef unsigned long long u;
extern const unsigned int offsets[];
extern const unsigned char code[] __attribute__((aligned(16)));
static const u values[] = {0,1,2,3,4,5,7,8,13,63,64,255,4095,4096,65535,0x7fffffff,0x80000000,0xffffffff,
 0x100000000,0x3fffffffffffffff,0x4000000000000001,0x7ffffffffffffffd,0x7fffffffffffffff,0x8000000000000000,
 0x8000000000000001,0xfffffffffffffffb,0xfffffffffffffffd,0xffffffffffffffff};
#define N (sizeof values / 8)
int main(void)
{
  static u st[512];
  for (int c = 0; c < CASES; c++) {
    u h = 1469598103934665603ULL, seed = 88172645463325252ULL;
    for (int i = 0; i < 1500; i++) {
      for (int k = 0; k < 512; k++) {
        seed ^= seed << 13; seed ^= seed >> 7; seed ^= seed << 17;
        st[k] = k >= 9 ? seed : (seed >> 60) < 11 ? values[(seed >> 20) % N] : seed;
      }
      if (i < (int) (N * N)) { st[0] = values[i % N]; st[2] = values[i / N]; }
      ((void (*)(u *)) (code + offsets[c]))(st);
      for (int k = 0; k < 512; k++) h = (h ^ st[k]) * 1099511628211ULL;
    }
    printf(\"%d %llx\\n\", c, h);
  }
  return 0;
}
" "Runs every case on 1500 states and prints one hash per case.")

(defun nelisp-vmproto-a64-test--run (dir compiler runner functions)
  "Build and run the driver over FUNCTIONS in DIR; return its output lines."
  (let ((source (expand-file-name "t.c" dir)) (asm (expand-file-name "code.s" dir))
        (file (expand-file-name "t" dir)) (offset 0) (offsets nil))
    (with-temp-file asm
      (insert ".text\n.balign 16\n.globl code\ncode:\n")
      (dolist (f functions)
        (push offset offsets) (cl-incf offset (length f))
        (insert ".byte " (mapconcat #'number-to-string f ",") "\n"))
      (insert ".section .note.GNU-stack,\"\",%progbits\n"))
    (with-temp-file source
      (insert (format "#define CASES %d\n" (length functions)) nelisp-vmproto-a64-test--driver
              "const unsigned int offsets[] = {" (mapconcat #'number-to-string (nreverse offsets) ",") "};\n"))
    (with-temp-buffer
      (unless (eql 0 (call-process compiler nil t nil "-O1" "-static" "-o" file source asm))
        (ert-fail (buffer-string))))
    (with-temp-buffer
      (let ((status (if runner (call-process runner nil t nil file) (call-process file nil t))))
        (unless (eql 0 status) (ert-fail (list status (buffer-string)))))
      (split-string (buffer-string) "\n" t))))

(ert-deftest nelisp-vmproto-a64-instructions-match-x86-64 ()
  (skip-unless (string-match-p "\\`x86_64" system-configuration))
  (let* ((gcc (nelisp-arm64-test-need (executable-find "gcc") "gcc for the host"))
         (agcc (nelisp-arm64-test-need (nelisp-arm64-test-tool "gcc") "AArch64 gcc"))
         (qemu (nelisp-arm64-test-need (or (executable-find "qemu-aarch64") (executable-find "qemu-aarch64-static"))
                                       "qemu-aarch64"))
         (dir (make-temp-file "nelisp-vmproto-a64" t)) (x86 nil) (arm nil) (tested 0))
    (unwind-protect
        (progn
          (dolist (case nelisp-vmproto-a64-test--cases)
            (let ((a (nelisp-vmproto-a64-test--function case t nil)))
              (cl-incf tested (length (cdr a)))
              (push (car a) arm)
              (push (car (nelisp-vmproto-a64-test--function case nil (cdr a))) x86)))
          (should (> tested 1000))
          (let ((want (nelisp-vmproto-a64-test--run dir gcc nil (reverse x86)))
                (got (nelisp-vmproto-a64-test--run dir agcc qemu (reverse arm))) (bad nil))
            (should (= (length want) (length nelisp-vmproto-a64-test--cases)))
            (cl-loop for w in want for g in got for case in nelisp-vmproto-a64-test--cases
                     unless (equal w g) do (push case bad))
            (when bad (ert-fail (format "%d of %d differ: %S" (length bad) (length want) (seq-take bad 40))))
            (should (= (length got) (length want)))))
      (delete-directory dir t))))

(ert-deftest nelisp-vmproto-a64-refuses-unset-conditions ()
  "A handler that tests a condition arm64 does not have must not be emitted."
  (dolist (ops '(((vmp-addi 0 4) (vmp-jcc 'b 'x)) ((vmp-shli 0 4) (vmp-jcc 'ne 'x))
                 ((vmp-andi32 0 4) (vmp-jcc 'ae 'x)) ((vmp-or64 0 1) (vmp-cmove 0 1))))
    (let ((vmp--a64 t) (vmp--flags nil) (vmp--bytes nil) (vmp--pos 0) (vmp--fix nil))
      (eval (car ops) t)
      (should-error (eval (cadr ops) t)))))

(ert-deftest nelisp-vmproto-a64-unit ()
  "arm64 Linux gets the loop, switched on, with arm64 relocations only."
  (let* ((unit (nelisp-vmproto-unit 'linux-aarch64)) (unit (if (keywordp (car unit)) unit (cdr unit)))
         (sections (plist-get unit :sections)))
    (should (= 2 (aref (cdr (assq 'data sections)) 0)))
    (should (= 0 (mod (length (cdr (assq 'text sections))) 4)))
    (should (cl-subsetp (delete-dups (mapcar (lambda (r) (plist-get r :type)) (plist-get unit :relocs)))
                        '(b26-pc adr-prel-pg-hi21 add-abs-lo12-nc)))))

(provide 'nelisp-vmproto-a64-test)
;;; nelisp-vmproto-a64-test.el ends here
