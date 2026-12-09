;;; nelisp-comp-handler-lowering.el --- LIMPLE handler lowering -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

(require 'comp)
(require 'nelisp-asm-x86_64)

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

(provide 'nelisp-comp-handler-lowering)
;;; nelisp-comp-handler-lowering.el ends here
