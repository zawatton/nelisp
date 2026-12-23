;;; nelisp-comp-handler-lowering.el --- LIMPLE handler lowering -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

(require 'comp)
(require 'nelisp-asm-x86_64)

(defvar nelisp-comp-backend--operator-lowerers)
(defvar nelisp-comp-limple--call-width)
(defvar nelisp-comp-limple--arity)
(defvar nelisp-comp-limple--locals)
(defvar nelisp-comp-limple--handler-continuations)
(defvar nelisp-comp-limple--helper-lowerers)
(declare-function nelisp-comp-limple--constant "nelisp-comp-limple" (object))
(declare-function nelisp-comp-limple--error "nelisp-comp-limple" (reason))
(declare-function nelisp-comp-limple--value "nelisp-comp-limple" (operand))
(declare-function nelisp-comp-limple--local "nelisp-comp-limple" (operand))
(declare-function nelisp-comp-limple--label "nelisp-comp-limple" (label))
(declare-function nelisp-comp-limple--relocation-root "nelisp-comp-limple" (key))

(defconst nelisp-comp-handler-lowering-operators
  '((push-handler . nelisp-comp-handler-lowering--push)
    (pop-handler . nelisp-comp-handler-lowering--pop)
    (fetch-handler . nelisp-comp-handler-lowering--fetch))
  "Lowering functions for insertion into the finalized LIMPLE dispatch.
Each takes (CONTEXT INSN).  CONTEXT supplies the assembler buffer (:buffer)
and :load (MVAR REG), :store (REG MVAR), :import (HELPER), :setjmp (),
:thread-cell (REG), :safepoint (INSN), :save (INSN) and :restore (INSN).
The frame layout must align RSP to 16 bytes before each call and use a
fixed call area.  :import and :setjmp emit calls, preserving ABI callee
saves.  :thread-cell loads &current_thread from current_thread_reloc.
:safepoint publishes the live-before map, :save copies the handler-edge
live slots to a dedicated spill area for this site, and :restore reloads
those slots before branching to the handler block.  The hooks share the
ordinary slot allocator and relocation machinery of the calling backend.")

(defun nelisp-comp-handler-lowering--push (context insn)
  (pcase-let* ((`(push-handler ,kind ,tag ,handler ,guarded) insn)
               (buf (plist-get context :buffer))
               (type (pcase kind ('catcher 0) ('condition-case 1)
                       (_ (signal 'native-ice (list "Unknown handler kind" insn))))))
    (funcall (plist-get context :safepoint) insn)
    (funcall (plist-get context :save) insn)
    (funcall (plist-get context :load) tag 'rdi)
    (nelisp-asm-x86_64-mov-imm32 buf 'rsi type)
    (funcall (plist-get context :import) 'push_handler)
    ;; lea 0x40(%rax), %rdi: the GNU handler's jump buffer.
    (nelisp-asm-x86_64-emit-bytes buf (unibyte-string #x48 #x8d #x78 #x40))
    (funcall (plist-get context :setjmp))
    (nelisp-asm-x86_64-emit-bytes buf (unibyte-string #x85 #xc0)) ; test %eax, %eax
    (nelisp-asm-x86_64-jz-rel32 buf guarded)
    (funcall (plist-get context :restore) insn)
    (nelisp-asm-x86_64-jmp-rel32 buf handler)))

(defun nelisp-comp-handler-lowering--unlink (context)
  "Unlink the handler chain head and keep the former head in RDX."
  (let ((buf (plist-get context :buffer)))
    (funcall (plist-get context :thread-cell) 'rax)
    (nelisp-asm-x86_64-mov-reg-mem-disp8 buf 'rax 'rax 0)
    (nelisp-asm-x86_64-mov-reg-mem-disp8 buf 'rdx 'rax #x68)
    (nelisp-asm-x86_64-mov-reg-mem-disp8 buf 'rcx 'rdx #x20)
    (nelisp-asm-x86_64-mov-mem-reg-disp8 buf 'rax #x68 'rcx)))

(defun nelisp-comp-handler-lowering--pop (context _insn)
  (nelisp-comp-handler-lowering--unlink context))

(defun nelisp-comp-handler-lowering--fetch (context insn)
  (nelisp-comp-handler-lowering--unlink context)
  (nelisp-asm-x86_64-mov-reg-mem-disp8 (plist-get context :buffer) 'rax 'rdx #x18)
  (funcall (plist-get context :store) 'rax (cadr insn)))

(defconst nelisp-comp-handler-lowering--calls
  '(call callref direct-call direct-callref)
  "LIMPLE operations whose call boundary can allocate or enter Lisp.")

(defun nelisp-comp-handler-lowering--effects (insn)
  "Return (DEF USES SAFEPOINT SUCCESSORS) for finalized INSN."
  (pcase insn
    (`(set ,dst ,src)
     (if (and (consp src) (memq (car src) nelisp-comp-handler-lowering--calls))
         (list dst (cddr src) t)
       (list dst (list src))))
    (`(,(or 'setimm 'set-par-to-local 'set-args-to-local 'fetch-handler) ,dst . ,_)
     (list dst))
    (`(set-rest-args-to-local ,dst) (list dst nil t))
    (`(push-handler ,_ ,tag ,handler ,guarded)
     (list nil (list tag) t (list handler guarded)))
    (`(cond-jump ,left ,right ,yes ,no)
     (list nil (list left right) nil (list yes no)))
    (`(cond-jump-narg-leq ,_ ,yes ,no) (list nil nil nil (list yes no)))
    (`(jump ,target) (list nil nil nil (list target)))
    (`(return ,value) (list nil (list value)))
    (`(,(or 'pop-handler 'inc-args 'phi 'assume 'comment 'unreachable) . ,_) nil)
    ((pred (lambda (form) (memq (car-safe form) nelisp-comp-handler-lowering--calls)))
     (list nil (cddr insn) t))
    (_ (signal 'native-ice (list "Unknown LIMPLE in safepoint analysis" insn)))))

(defun nelisp-comp-handler-lowering-stack-maps (blocks operand-slot)
  "Return (SAFEPOINTS . CONTINUATIONS) for finalized LIMPLE BLOCKS.
Both tables are keyed by instruction identity.  SAFEPOINTS contains
live-before slots, including call operands.  CONTINUATIONS contains the
slots live at each landing block's entry, before fetch-handler defines its
destination.  OPERAND-SLOT returns the physical slot of an operand, or nil
when the backend materializes it from an immediate or a traced unit owner.
The latter does not apply to destinations, which always kill their slot.
Keep the calling activation's entire argument lease for the MANY cursor."
  (let ((entry-live (make-hash-table :test 'eq))
        (safepoints (make-hash-table :test 'eq))
        (continuations (make-hash-table :test 'eq))
        (reverse-blocks (make-hash-table :test 'eq))
        (changed t))
    (maphash (lambda (label block)
               (puthash label (reverse (comp-block-insns block)) reverse-blocks))
             blocks)
    (while changed
      (setq changed nil)
      (maphash
       (lambda (label insns)
         (let (live)
           (dolist (insn insns)
             (let* ((effects (nelisp-comp-handler-lowering--effects insn))
                    (dst (nth 0 effects))
                    (uses (nth 1 effects))
                    (safepoint (nth 2 effects))
                    (successors (nth 3 effects))
                    (killed (and (comp-mvar-p dst) (comp-mvar-slot dst))))
               (dolist (successor successors)
                 (unless (gethash successor blocks)
                   (signal 'native-ice (list "Missing LIMPLE successor" label insn)))
                 (setq live (cl-union live (gethash successor entry-live))))
               (when killed (setq live (remq killed live)))
               (dolist (operand uses)
                 (let ((slot (funcall operand-slot operand)))
                   (when slot (cl-pushnew slot live))))
               (when safepoint (puthash insn (vconcat live) safepoints))
               (when (eq (car insn) 'push-handler)
                 (puthash insn (vconcat (gethash (nth 3 insn) entry-live))
                          continuations))))
           (unless (and (cl-subsetp live (gethash label entry-live))
                        (cl-subsetp (gethash label entry-live) live))
             (puthash label live entry-live)
             (setq changed t))))
       reverse-blocks))
    (cons safepoints continuations)))


;; Stage 3's dispatcher accepts a finalized GNU instruction and returns one
;; checked plan instruction. The older assembler entry points above remain
;; available to the raw-word ABI harness.
(defun nelisp-comp-handler-lowering-register ()
  "Register the native handler operators with the finalized LIMPLE backend."
  (dolist (entry '((push-handler . nelisp-comp-handler-lowering--plan)
                   (pop-handler . nelisp-comp-handler-lowering--plan)
                   (fetch-handler . nelisp-comp-handler-lowering--plan)))
    (cl-pushnew entry nelisp-comp-backend--operator-lowerers :key #'car :test #'eq))
  (dolist (helper '(specbind helper_unwind_protect record_unwind_current_buffer
                    record_unwind_protect_excursion helper_save_restriction
                    helper_unbind_n))
    (cl-pushnew (cons helper #'nelisp-comp-handler-lowering--cleanup)
                nelisp-comp-limple--helper-lowerers :key #'car :test #'eq)))

(defun nelisp-comp-handler-lowering--plan (instruction)
  (pcase instruction
    (`(push-handler ,kind ,tag ,landing ,guarded)
     (unless (memq kind '(catcher condition-case))
       (nelisp-comp-limple--error "Invalid native handler kind"))
     (setq nelisp-comp-limple--call-width (max 3 nelisp-comp-limple--call-width))
     (list 'handler-push kind
           (nelisp-comp-limple--value tag)
           (and (eq kind 'condition-case)
                (nelisp-comp-limple--relocation-root '(handler-match)))
           (nelisp-comp-limple--label landing)
           (nelisp-comp-limple--label guarded)
           (mapcar (lambda (slot)
                     (+ 1 nelisp-comp-limple--arity
                        (if (eq slot 'scratch)
                            (1- nelisp-comp-limple--locals)
                          slot)))
                   (gethash instruction nelisp-comp-limple--handler-continuations))))
    ('(pop-handler) '(handler-pop))
    (`(fetch-handler ,destination)
     (list 'handler-fetch (nelisp-comp-limple--local destination)))
    (_ (nelisp-comp-limple--error "Invalid native handler operation"))))

(defun nelisp-comp-handler-lowering--cleanup (form destination)
  (let ((helper (cadr form))
        (args (cddr form))
        (nil-slot (and destination (nelisp-comp-limple--constant nil))))
    (if (eq helper 'helper_unbind_n)
        (let ((count (car args)))
          (unless (and (null (cdr args)) (comp-mvar-p count)
                       (comp-cstr-imm-vld-p count)
                       (natnump (comp-cstr-imm count)))
            (nelisp-comp-limple--error "Nonconstant native unbind count"))
          (if (zerop (comp-cstr-imm count))
              (and destination (list 'move destination nil-slot))
            (list 'handler-unbind (comp-cstr-imm count) destination nil-slot)))
      (let ((slots (cons (if (eq helper 'specbind)
                             (nelisp-comp-limple--relocation-root '(literal . specbind))
                           (nelisp-comp-limple--constant helper))
                         (mapcar #'nelisp-comp-limple--value args))))
        (setq nelisp-comp-limple--call-width
              (max (length slots) nelisp-comp-limple--call-width))
        (list 'handler-cleanup (nelisp-comp-limple--relocation-root '(handler-cleanup))
              slots destination nil-slot)))))

(provide 'nelisp-comp-handler-lowering)
;;; nelisp-comp-handler-lowering.el ends here
