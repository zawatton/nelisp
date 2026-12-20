;;; nelisp-vmproto-arm64.el --- ARM64 back end of the byte-code executor generator -*- lexical-binding: t; -*-
;; The helpers of scripts/nelisp-vmproto.el (`vmp--defop') call the `vmp-arm64-*' functions below when
;; `vmp--backend' is `arm64'.  Nothing here knows the handlers.
;;
;; Logical x86-64 register numbers map to: rax x9, rcx x3, rdx x2, rbx x19, rsp sp, rbp x20, rsi x1, rdi x0,
;; r8 x4, r9 x5, r10 x10, r11 x11, r12 x21, r13 x22, r14 x23, r15 x24; xmm0 x12, xmm1 x13.
;; x16 and x17 are the helper temporaries; x18 is never used; x29 and x30 only by `vmp-arm64-enter'/`-leave'.
;;
;; Flags: a helper whose x86-64 instruction sets flags uses the S form of the same width (adds, subs, ands),
;; except shifts and or, which set none here (checked by `vmp-arm64-flag-check'), and an operation whose
;; destination is sp.  A helper that leaves the flags alone never changes NZCV, not even through temporaries.
(require 'cl-lib)
(require 'nelisp-asm-arm64)
(defvar vmp--bytes) (defvar vmp--pos) (defvar vmp--labels) (defvar vmp--fix) (defvar vmp--relocs)
(defvar vmp--backend) (defvar vmp--tracing) (defvar vmp--trace-log) (defvar vmp--stubs) (defvar vmp--vf)
(defvar vmp-handlers)
(declare-function vmp--b "nelisp-vmproto")

(defconst vmp-arm64--map [9 3 2 19 31 20 1 0 4 5 10 11 21 22 23 24]
  "ARM64 register number of each logical x86-64 register (4 = rsp is 31 = sp).")
(defconst vmp-arm64--t1 16)
(defconst vmp-arm64--t2 17)
(defvar vmp-arm64--t2-busy nil "Non-nil while x17 holds a value or an address, so it is no immediate temporary.")
(defvar vmp-arm64--at-used nil "Set by `vmp-arm64--addr' when it wrote its address temporary.")

(defun vmp-arm64--r (n)
  "ARM64 number of logical register N (sp gives 31)."
  (unless (and (integerp n) (<= 0 n 15)) (error "vmproto-arm64: bad register %S" n))
  (aref vmp-arm64--map n))
(defun vmp-arm64--g (n)
  "Like `vmp-arm64--r' but rejects rsp."
  (when (eql n 4) (error "vmproto-arm64: rsp is not valid in this operand"))
  (vmp-arm64--r n))
(defun vmp-arm64--w (word) (vmp--b word (ash word -8) (ash word -16) (ash word -24)))
(defun vmp-arm64--imm-temp ()
  (when vmp-arm64--t2-busy (error "vmproto-arm64: operand needs two temporaries"))
  vmp-arm64--t2)

;; ---- constants ----
(defun vmp-arm64--mov-imm (sf rd v)
  "Load V into RD: SF 1 sign-extends a 32-bit V to 64 bits, SF 0 loads a 32-bit V and clears the upper half."
  (unless (and (integerp v) (<= (- (ash 1 31)) v (if (= sf 1) (1- (ash 1 31)) #xFFFFFFFF)))
    (error "vmproto-arm64: constant %S does not fit" v))
  (let* ((u (logand v #xFFFFFFFF)) (lo (logand u 65535)) (hi (ash u -16)))
    (cond ((and (= sf 1) (<= 0 v 65535)) (vmp-arm64--w (nelisp-asm-arm64-enc-movwide 1 2 rd v 0)))
          ((and (= sf 1) (<= -65536 v -1)) (vmp-arm64--w (nelisp-asm-arm64-enc-movwide 1 0 rd (logand (lognot v) 65535) 0)))
          ((and (= sf 0) (<= u 65535)) (vmp-arm64--w (nelisp-asm-arm64-enc-movwide 0 2 rd u 0)))
          ((and (= sf 0) (>= u #xFFFF0000)) (vmp-arm64--w (nelisp-asm-arm64-enc-movwide 0 0 rd (logand (lognot u) 65535) 0)))
          ((and (or (= sf 0) (>= v 0)) (= lo 0)) (vmp-arm64--w (nelisp-asm-arm64-enc-movwide sf 2 rd hi 1)))
          ((or (= sf 0) (>= v 0))
           (vmp-arm64--w (nelisp-asm-arm64-enc-movwide sf 2 rd lo 0))
           (vmp-arm64--w (nelisp-asm-arm64-enc-movwide sf 3 rd hi 1)))
          (t (vmp-arm64--w (nelisp-asm-arm64-enc-movwide 1 0 rd (logand (lognot lo) 65535) 0))
             (vmp-arm64--w (nelisp-asm-arm64-enc-movwide 1 3 rd hi 1))))))

(defun vmp-arm64--mov (rd rn)
  "RD = RN (64 bits); either may be sp."
  (vmp-arm64--w (if (or (= rd 31) (= rn 31))
                    (nelisp-asm-arm64-enc-addsub-imm 1 0 0 rd rn 0)
                  (nelisp-asm-arm64-enc-logic-reg 1 1 rd 31 rn))))

;; ---- add / subtract ----
(defun vmp-arm64--addsub-reg (sf sub s rd rn rm)
  "RD = RN +/- RM.  RN or a non-flag RD may be sp (extended-register form)."
  (vmp-arm64--w (if (or (= rn 31) (and (= rd 31) (= s 0)))
                    (nelisp-asm-arm64-enc-addsub-ext sf sub s rd rn rm 3 0)
                  (nelisp-asm-arm64-enc-addsub-reg sf sub s rd rn rm))))
(defun vmp-arm64--addsub-imm (sf sub s rd rn v)
  "RD = RN +/- V (V signed); negative V swaps add and sub, an unencodable V goes through x17."
  (let ((mag (abs v)) (sub2 (if (< v 0) (- 1 sub) sub)))
    (cond ((<= mag 4095) (vmp-arm64--w (nelisp-asm-arm64-enc-addsub-imm sf sub2 s rd rn mag)))
          ((and (= 0 (% mag 4096)) (<= (/ mag 4096) 4095))
           (vmp-arm64--w (nelisp-asm-arm64-enc-addsub-imm sf sub2 s rd rn (/ mag 4096) t)))
          (t (let ((tmp (vmp-arm64--imm-temp)))
               (vmp-arm64--mov-imm sf tmp v)
               (vmp-arm64--addsub-reg sf sub s rd rn tmp))))))
(defun vmp-arm64--s (rd) "S bit: sp as a destination cannot set flags." (if (= rd 31) 0 1))
(defun vmp-arm64--add-shifted (rd rn rm lg)
  "RD = RN + (RM << LG)."
  (vmp-arm64--w (if (= rn 31)
                    (nelisp-asm-arm64-enc-addsub-ext 1 0 0 rd rn rm 3 lg)
                  (nelisp-asm-arm64-enc-addsub-reg 1 0 0 rd rn rm 0 lg))))

;; ---- memory operands ----
(defun vmp-arm64--parse-mem (rm)
  (unless (and (consp rm) (eq (car rm) 'M)) (error "vmproto-arm64: bad memory operand %S" rm))
  (let ((scale (or (nth 4 rm) 1)))
    (unless (memq scale '(1 2 4 8)) (error "vmproto-arm64: bad scale %S" scale))
    (list (vmp-arm64--r (nth 1 rm)) (nth 2 rm) (and (nth 3 rm) (vmp-arm64--g (nth 3 rm))) scale)))

(defun vmp-arm64--addr (rm size at)
  "Resolve memory operand RM for an access of SIZE bytes.  Return (KIND BASE X): `uimm' and `simm' take a
byte offset X, `reg' an index register X with a flag for the scaled form.  Code needed for the address
goes into temporary AT."
  (pcase-let* ((`(,base ,disp ,idx ,scale) (vmp-arm64--parse-mem rm))
               (lg (pcase scale (1 0) (2 1) (4 2) (_ 3))))
    (cond
     ((and idx (= disp 0) (or (= scale 1) (= scale size)))
      (list 'reg base (cons idx (> scale 1))))
     (t
      (when idx (vmp-arm64--add-shifted at base idx lg) (setq base at vmp-arm64--at-used t))
      (cond ((and (>= disp 0) (= 0 (% disp size)) (<= (/ disp size) 4095)) (list 'uimm base disp))
            ((<= -256 disp 255) (list 'simm base disp))
            (t (setq vmp-arm64--at-used t)
               (vmp-arm64--addsub-imm 1 0 0 at base disp) (list 'uimm at 0)))))))

(defun vmp-arm64--mem-op (load-p size rt rm at &optional opc)
  "Load into or store from RT (31 stores xzr) the SIZE bytes at RM; temporary AT."
  (let* ((a (vmp-arm64--addr rm size at)) (lg (pcase size (1 0) (2 1) (4 2) (8 3)))
         (opc (or opc (if load-p 1 0))))
    (vmp-arm64--w
     (pcase (car a)
       ('uimm (nelisp-asm-arm64-enc-ldst-uimm lg opc rt (nth 1 a) (nth 2 a)))
       ('simm (nelisp-asm-arm64-enc-ldst-simm lg opc rt (nth 1 a) (nth 2 a)))
       (_ (nelisp-asm-arm64-enc-ldst-reg lg opc rt (nth 1 a) (car (nth 2 a)) (cdr (nth 2 a))))))))

(defun vmp-arm64--rmw (rm size fn &optional store-p sp-ok)
  "Call FN with the number of the register holding RM; memory RM is loaded into x16 and, with STORE-P,
stored back (address temporary x17).  A register operand of rsp (31) is accepted only with SP-OK:
elsewhere register 31 would encode xzr."
  (if (integerp rm)
      (funcall fn (if sp-ok (vmp-arm64--r rm) (vmp-arm64--g rm)))
    (let ((vmp-arm64--at-used nil))
      (vmp-arm64--mem-op t size vmp-arm64--t1 rm vmp-arm64--t2)
      (let ((vmp-arm64--t2-busy vmp-arm64--at-used))
        (funcall fn vmp-arm64--t1)
        (when store-p (vmp-arm64--mem-op nil size vmp-arm64--t1 rm vmp-arm64--t2))))))

;; ---- moves and addresses ----
(defun vmp-arm64-mov-load (reg rm)
  (let ((rd (vmp-arm64--g reg)))
    (if (integerp rm) (vmp-arm64--mov rd (vmp-arm64--r rm))
      (vmp-arm64--mem-op t 8 rd rm vmp-arm64--t1))))
(defun vmp-arm64-mov-store (reg rm)
  (if (integerp rm)
      (vmp-arm64--mov (vmp-arm64--g rm) (vmp-arm64--r reg))
    (let ((rt (vmp-arm64--r reg)))
      (if (= rt 31)
          (let ((vmp-arm64--t2-busy t))
            (vmp-arm64--mov vmp-arm64--t2 31)
            (vmp-arm64--mem-op nil 8 vmp-arm64--t2 rm vmp-arm64--t1))
        (vmp-arm64--mem-op nil 8 rt rm vmp-arm64--t1)))))
(defun vmp-arm64-mov (dst src) (vmp-arm64--mov (vmp-arm64--g dst) (vmp-arm64--r src)))
(defun vmp-arm64-ld (reg base disp) (vmp-arm64-mov-load reg (list 'M base disp)))
(defun vmp-arm64-st (base disp reg) (vmp-arm64-mov-store reg (list 'M base disp)))
(defun vmp-arm64-sti (base disp imm) (vmp-arm64-stimm (list 'M base disp) imm))
(defun vmp-arm64-stimm (rm imm)
  "Store the sign-extended 32-bit IMM in the 8 bytes at RM."
  (if (= imm 0)
      (vmp-arm64--mem-op nil 8 31 rm vmp-arm64--t1)
    (vmp-arm64--mov-imm 1 vmp-arm64--t1 imm)
    (vmp-arm64--mem-op nil 8 vmp-arm64--t1 rm vmp-arm64--t2)))

(defun vmp-arm64--lea64 (rd rm)
  (pcase-let ((`(,base ,disp ,idx ,scale) (vmp-arm64--parse-mem rm)))
    (if idx
        (progn (vmp-arm64--add-shifted rd base idx (pcase scale (1 0) (2 1) (4 2) (_ 3)))
               (unless (= disp 0) (vmp-arm64--addsub-imm 1 0 0 rd rd disp)))
      (vmp-arm64--addsub-imm 1 0 0 rd base disp))))
(defun vmp-arm64-lea (reg rm) (vmp-arm64--lea64 (vmp-arm64--g reg) rm))
(defun vmp-arm64-lea32 (reg rm)
  "REG = low 32 bits of the address RM, upper half cleared."
  (let ((rd (vmp-arm64--g reg)))
    (pcase-let ((`(,base ,disp ,idx ,_scale) (vmp-arm64--parse-mem rm)))
      (if (and (not idx) (/= base 31) (<= (abs disp) 4095))
          (vmp-arm64--w (nelisp-asm-arm64-enc-addsub-imm 0 (if (< disp 0) 1 0) 0 rd base (abs disp)))
        (vmp-arm64--lea64 rd rm)
        (vmp-arm64--w (nelisp-asm-arm64-enc-logic-reg 0 1 rd 31 rd))))))
(defun vmp-arm64-movi32 (reg imm) (vmp-arm64--mov-imm 0 (vmp-arm64--g reg) imm))
(defun vmp-arm64-movi64 (reg imm) (vmp-arm64--mov-imm 1 (vmp-arm64--g reg) imm))
(defun vmp-arm64-movq-to-xmm (x r)
  (unless (memq x '(0 1)) (error "vmproto-arm64: bad xmm %S" x))
  (vmp-arm64--mov (+ 12 x) (vmp-arm64--g r)))
(defun vmp-arm64-movq-from-xmm (r x)
  (unless (memq x '(0 1)) (error "vmproto-arm64: bad xmm %S" x))
  (vmp-arm64--mov (vmp-arm64--g r) (+ 12 x)))

(defun vmp-arm64--movzx (size reg rm)
  (unless (consp rm) (error "vmproto-arm64: movzx of a register is not supported"))
  (vmp-arm64--mem-op t size (vmp-arm64--g reg) rm vmp-arm64--t1))
(defun vmp-arm64-movzx8 (reg rm) (vmp-arm64--movzx 1 reg rm))
(defun vmp-arm64-movzx16 (reg rm) (vmp-arm64--movzx 2 reg rm))

(defun vmp-arm64--cmov (cc reg rm)
  (let ((rd (vmp-arm64--g reg)))
    (if (integerp rm)
        (vmp-arm64--w (nelisp-asm-arm64-enc-csel 1 rd (vmp-arm64--g rm) rd cc))
      (vmp-arm64--mem-op t 8 vmp-arm64--t1 rm vmp-arm64--t2)
      (vmp-arm64--w (nelisp-asm-arm64-enc-csel 1 rd vmp-arm64--t1 rd cc)))))
(defun vmp-arm64-cmovl (reg rm) (vmp-arm64--cmov 'lt reg rm))
(defun vmp-arm64-cmove (reg rm) (vmp-arm64--cmov 'eq reg rm))
(defun vmp-arm64-cmovg (reg rm) (vmp-arm64--cmov 'gt reg rm))
(defun vmp-arm64-cmovle (reg rm) (vmp-arm64--cmov 'le reg rm))
(defun vmp-arm64-cmovge (reg rm) (vmp-arm64--cmov 'ge reg rm))

;; ---- arithmetic (flags set at the width of the x86-64 instruction) ----
(defun vmp-arm64--imm8 (imm)
  (unless (and (integerp imm) (<= -128 imm 127))
    (error "vmproto: constant %S does not fit a sign-extended byte" imm))
  imm)
(defun vmp-arm64--add-op (sub rm imm &optional wide)
  "RM +/-= IMM, 64 bits, flags set (not when RM is sp)."
  (unless wide (vmp-arm64--imm8 imm))
  (vmp-arm64--rmw rm 8 (lambda (rd) (vmp-arm64--addsub-imm 1 sub (vmp-arm64--s rd) rd rd imm)) t t))
(defun vmp-arm64-addi (rm imm) (vmp-arm64--add-op 0 rm imm))
(defun vmp-arm64-subi (rm imm) (vmp-arm64--add-op 1 rm imm))
(defun vmp-arm64-addi32 (rm imm) (vmp-arm64--add-op 0 rm imm t))
(defun vmp-arm64-addm1 (base disp imm) (vmp-arm64-addi (list 'M base disp) imm))
(defun vmp-arm64-subm1 (base disp imm) (vmp-arm64-subi (list 'M base disp) imm))
(defun vmp-arm64-dec (rm)
  (vmp-arm64--rmw rm 8 (lambda (rd) (vmp-arm64--addsub-imm 1 1 1 rd rd 1)) t))
(defun vmp-arm64-neg (rm)
  (vmp-arm64--rmw rm 8 (lambda (rd) (vmp-arm64--w (nelisp-asm-arm64-enc-addsub-reg 1 1 1 rd 31 rd))) t))
(defun vmp-arm64-addi-r (dst src)
  (let ((rs (vmp-arm64--g src)))
    (vmp-arm64--rmw dst 8 (lambda (rd) (vmp-arm64--addsub-reg 1 0 (vmp-arm64--s rd) rd rd rs)) t t)))
(defun vmp-arm64-sub64 (reg rm)
  (let ((rs (vmp-arm64--g reg)))
    (vmp-arm64--rmw rm 8 (lambda (rd) (vmp-arm64--addsub-reg 1 1 1 rd rd rs)) t)))
(defun vmp-arm64-cmp64 (reg rm)
  (let ((rs (vmp-arm64--g reg)))
    (vmp-arm64--rmw rm 8 (lambda (rn) (vmp-arm64--addsub-reg 1 1 1 31 rn rs)) nil t)))
(defun vmp-arm64--cmp-imm (sf rm imm)
  (vmp-arm64--rmw rm (if (= sf 1) 8 4) (lambda (rn) (vmp-arm64--addsub-imm sf 1 1 31 rn imm)) nil t))
(defun vmp-arm64-cmpi (rm imm) (vmp-arm64--cmp-imm 1 rm (vmp-arm64--imm8 imm)))
(defun vmp-arm64-cmpi32 (rm imm) (vmp-arm64--cmp-imm 1 rm imm))
(defun vmp-arm64-cmp32i (rm imm) (vmp-arm64--cmp-imm 0 rm (vmp-arm64--imm8 imm)))
(defun vmp-arm64-cmpb (rm imm)
  "Byte compare of memory RM with the signed byte IMM (x16 = sign-extended byte)."
  (unless (consp rm) (error "vmproto-arm64: cmpb of a register is not supported"))
  (vmp-arm64--imm8 imm)
  (vmp-arm64--mem-op t 1 vmp-arm64--t1 rm vmp-arm64--t1 3)
  (vmp-arm64--addsub-imm 0 1 1 31 vmp-arm64--t1 imm))

(defun vmp-arm64--shift (rm imm enc)
  (unless (and (integerp imm) (<= 0 imm 63)) (error "vmproto-arm64: bad shift count %S" imm))
  (vmp-arm64--rmw rm 8 (lambda (rd) (vmp-arm64--w (funcall enc 1 rd rd imm))) t))
(defun vmp-arm64-sari (rm imm) (vmp-arm64--shift rm imm #'nelisp-asm-arm64-enc-asr-imm))
(defun vmp-arm64-shli (rm imm) (vmp-arm64--shift rm imm #'nelisp-asm-arm64-enc-lsl-imm))
(defun vmp-arm64-shri (rm imm) (vmp-arm64--shift rm imm #'nelisp-asm-arm64-enc-lsr-imm))

(defun vmp-arm64-or32 (reg rm)
  (let ((rs (vmp-arm64--g reg)))
    (vmp-arm64--rmw rm 4 (lambda (rd) (vmp-arm64--w (nelisp-asm-arm64-enc-logic-reg 0 1 rd rd rs))) t)))
(defun vmp-arm64-or64 (reg rm)
  (let ((rs (vmp-arm64--g reg)))
    (vmp-arm64--rmw rm 8 (lambda (rd) (vmp-arm64--w (nelisp-asm-arm64-enc-logic-reg 1 1 rd rd rs))) t)))

;; ---- logic (ANDS: ZF and SF from the result, CF = OF = 0, as x86-64) ----
(defun vmp-arm64--logic-imm (sf rd rn value)
  "ANDS RD, RN, #VALUE (VALUE unsigned at the operand width; RD 31 = tst), through x17 when unencodable."
  (if (nelisp-asm-arm64-bitmask-imm sf value)
      (vmp-arm64--w (nelisp-asm-arm64-enc-logic-imm sf 3 rd rn value))
    (let ((tmp (vmp-arm64--imm-temp)))
      (vmp-arm64--mov-imm sf tmp (if (and (= sf 1) (> value #x7FFFFFFF)) (- value (ash 1 64)) value))
      (vmp-arm64--w (nelisp-asm-arm64-enc-logic-reg sf 3 rd rn tmp)))))
(defun vmp-arm64--and-imm (sf rm v)
  (unless (and (integerp v) (<= (- (ash 1 31)) v (if (= sf 1) (1- (ash 1 31)) #xFFFFFFFF)))
    (error "vmproto-arm64: constant %S does not fit" v))
  (vmp-arm64--rmw rm (if (= sf 1) 8 4)
                  (lambda (rd) (vmp-arm64--logic-imm sf rd rd (logand v (if (= sf 1) (1- (ash 1 64)) #xFFFFFFFF)))) t))
(defun vmp-arm64-andi32 (rm imm) (vmp-arm64--and-imm 0 rm (vmp-arm64--imm8 imm)))
(defun vmp-arm64-andi (rm imm) (vmp-arm64--and-imm 1 rm (vmp-arm64--imm8 imm)))
(defun vmp-arm64-and32i32 (rm imm) (vmp-arm64--and-imm 0 rm imm))
(defun vmp-arm64-and64i32 (rm imm)
  (unless (<= (- (ash 1 31)) imm (1- (ash 1 31))) (error "vmproto-arm64: constant %S does not fit" imm))
  (vmp-arm64--and-imm 1 rm imm))
(defun vmp-arm64-and32 (dst src)
  (let ((rs (vmp-arm64--g src)) (rd (vmp-arm64--g dst)))
    (vmp-arm64--w (nelisp-asm-arm64-enc-logic-reg 0 3 rd rd rs))))
(defun vmp-arm64-test32 (a b)
  (vmp-arm64--w (nelisp-asm-arm64-enc-logic-reg 0 3 31 (vmp-arm64--g a) (vmp-arm64--g b))))
(defun vmp-arm64-test64 (a b)
  (vmp-arm64--w (nelisp-asm-arm64-enc-logic-reg 1 3 31 (vmp-arm64--g a) (vmp-arm64--g b))))
(defun vmp-arm64-testi8 (rm imm)
  "TST of the low byte of RM with IMM (-128..255).  Z is exact; N is always clear (callers use e/ne)."
  (unless (and (integerp imm) (<= -128 imm 255)) (error "vmproto: constant %S does not fit a byte" imm))
  (vmp-arm64--rmw rm 1
                  (lambda (rn) (vmp-arm64--logic-imm 0 31 rn (logand imm 255)))))

;; ---- control flow ----
(defconst vmp-arm64--cc '((o . vs) (b . lo) (ae . hs) (ne . ne) (le . le) (e . eq) (l . lt) (ge . ge) (g . gt) (a . hi)))
(defun vmp-arm64-jcc (cc label)
  (let ((c (or (cdr (assq cc vmp-arm64--cc)) (error "vmproto-arm64: bad condition %S" cc))))
    (push (list vmp--pos label 'bcond c) vmp--fix)
    (vmp-arm64--w (nelisp-asm-arm64-enc-bcond c 0))))
(defun vmp-arm64-jmp (label)
  (push (list vmp--pos label 'b nil) vmp--fix)
  (vmp-arm64--w (nelisp-asm-arm64-enc-b 0)))
(defun vmp-arm64-lea-label (reg label)
  (let ((rd (vmp-arm64--g reg)))
    (push (list vmp--pos label 'adr rd) vmp--fix)
    (vmp-arm64--w (nelisp-asm-arm64-enc-adr rd 0))))
(defun vmp-arm64-jmp-mem (rm)
  (vmp-arm64--mem-op t 8 vmp-arm64--t1 rm vmp-arm64--t1)
  (vmp-arm64--w (nelisp-asm-arm64-enc-br vmp-arm64--t1)))
(defun vmp-arm64-call-sym (sym)
  (push (list :offset vmp--pos :type 'b26-pc :symbol sym :addend 0 :section 'text) vmp--relocs)
  (vmp-arm64--w (nelisp-asm-arm64-enc-b 0 t))
  (vmp-arm64--mov 9 0))
(defun vmp-arm64-lea-sym (reg sym)
  (let ((rd (vmp-arm64--g reg)))
    (push (list :offset vmp--pos :type 'adr-prel-pg-hi21 :symbol sym :addend 0 :section 'text) vmp--relocs)
    (vmp-arm64--w (nelisp-asm-arm64-enc-adrp rd))
    (push (list :offset vmp--pos :type 'add-abs-lo12-nc :symbol sym :addend 0 :section 'text) vmp--relocs)
    (vmp-arm64--w (nelisp-asm-arm64-enc-addsub-imm 1 0 0 rd rd 0))))
(defun vmp-arm64-ret ()
  "Return the logical rax: AAPCS64 callers read the result from x0."
  (vmp-arm64--mov 0 9)
  (vmp-arm64--w (nelisp-asm-arm64-enc-ret)))

;; ---- entry and exit frame (80 bytes, one subtraction) ----
;; +0 previous block word 2168 (stored by the caller of this helper), +8 x24, +16 x23, +24 x22, +32 x21,
;; +40 x29 (recorded only), +48 x19, +56 x30, +64 x20, +72 zero.
(defconst vmp-arm64--frame '((8 . 24) (16 . 23) (24 . 22) (32 . 21) (40 . 29) (48 . 19) (56 . 30) (64 . 20)))
(defun vmp-arm64-enter ()
  (vmp-arm64--w (nelisp-asm-arm64-enc-addsub-imm 1 1 0 31 31 80))
  (dolist (f vmp-arm64--frame)
    (vmp-arm64--w (nelisp-asm-arm64-enc-ldst-uimm 3 0 (cdr f) 31 (car f))))
  (vmp-arm64--w (nelisp-asm-arm64-enc-ldst-uimm 3 0 31 31 72)))
(defun vmp-arm64-pop-pad (reg) (vmp-arm64-mov-load reg (list 'M 4 0)))
(defun vmp-arm64-leave ()
  (dolist (f vmp-arm64--frame)
    (unless (= (cdr f) 29)                  ; x29 is never changed by the loop
      (vmp-arm64--w (nelisp-asm-arm64-enc-ldst-uimm 3 1 (cdr f) 31 (car f)))))
  (vmp-arm64--w (nelisp-asm-arm64-enc-addsub-imm 1 0 0 31 31 80)))

;; ---- resolution ----
(defun vmp-arm64-finish ()
  "Resolve the label fixups and return the text (unibyte, length a multiple of 4)."
  (unless (= 0 (% vmp--pos 4)) (error "vmproto-arm64: text length %d is not a multiple of 4" vmp--pos))
  (let ((out (make-vector vmp--pos 0)) (i 0))
    (dolist (b (reverse vmp--bytes)) (aset out i b) (setq i (1+ i)))
    (dolist (f vmp--fix)
      (pcase-let* ((`(,at ,label ,kind ,arg) f)
                   (to (cdr (assq label vmp--labels))))
        (unless to (error "vmproto: label %S" label))
        (let ((word (condition-case nil
                        (pcase kind
                          ('bcond (nelisp-asm-arm64-enc-bcond arg (- to at)))
                          ('b (nelisp-asm-arm64-enc-b (- to at)))
                          ('adr (nelisp-asm-arm64-enc-adr arg (- to at))))
                      (nelisp-asm-arm64-error (error "vmproto-arm64: %S at %d cannot reach %S (%d bytes)" kind at label (- to at))))))
          (dotimes (j 4) (aset out (+ at j) (logand (ash word (* -8 j)) 255))))))
    (apply #'unibyte-string (append out nil))))

(defun vmp-arm64-assemble (thunk)
  "Run THUNK with the arm64 back end on empty state; return (TEXT . RELOCS)."
  (let ((vmp--backend 'arm64) (vmp--bytes nil) (vmp--pos 0) (vmp--labels nil) (vmp--fix nil) (vmp--relocs nil)
        (vmp--stubs nil) (vmp--vf 0) (vmp--tracing nil) (vmp-arm64--t2-busy nil))
    (funcall thunk)
    (cons (vmp-arm64-finish) (reverse vmp--relocs))))
(provide 'nelisp-vmproto-arm64)
