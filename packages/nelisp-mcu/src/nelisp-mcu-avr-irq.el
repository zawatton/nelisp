;;; nelisp-mcu-avr-irq.el --- AVR deferred interrupt support -*- lexical-binding: t; -*-

;; This module describes the bounded IRQ ABI consumed by the AVR AOT backend.
;; The ISR side only stores source IDs in statically allocated SRAM; Lisp
;; handlers are called by `nelisp-mcu-dispatch' in foreground context.

(require 'cl-lib)

(defun nelisp-mcu-avr-irq--inc (asm reg) (nelisp-mcu-avr-subi asm reg 255))
(defun nelisp-mcu-avr-irq--dec (asm reg) (nelisp-mcu-avr-subi asm reg 1))
(defun nelisp-mcu-avr-irq--andi (asm reg value) (nelisp-mcu-avr--imm asm #x7000 reg value))
(defun nelisp-mcu-avr-irq--ori (asm reg value) (nelisp-mcu-avr--imm asm #x6000 reg value))

(defconst nelisp-mcu-avr-irq-ring-size 16
  "Number of deferred IRQ events retained before overflow becomes sticky.")
(defconst nelisp-mcu-avr-irq-sources
  '((timer0-compa . ((uno . 14) (mega . 21)))
    (timer0-ovf . ((uno . 16) (mega . 23)))
    (uart0-rx . ((uno . 18) (mega . 25)))
    (uart0-udre . ((uno . 19) (mega . 26)))
    (adc . ((uno . 21) (mega . 29)))
    (int0 . ((uno . 1) (mega . 1)))
    (pcint0 . ((uno . 3) (mega . 9))))
  "Supported AVR IRQ source and ATmega vector-number mapping.")

(defvar nelisp-mcu-avr-irq-handlers nil
  "Alist of declared IRQ source symbols and their quoted handler symbols.")

(defmacro nelisp-mcu-defirq (source handler)
  "Declare deferred interrupt SOURCE handled by quoted HANDLER symbol."
  (unless (and (symbolp source) (symbolp handler))
    (error "IRQ source and handler must be symbols"))
  `(nelisp-mcu-avr-irq-declare ',source ',handler))

(defun nelisp-mcu-avr-irq-declare (source handler)
  "Register SOURCE to call HANDLER after interrupt return."
  (unless (assq source nelisp-mcu-avr-irq-sources)
    (error "Unsupported AVR IRQ source: %S" source))
  (let ((old (assq source nelisp-mcu-avr-irq-handlers)))
    (if old (setcdr old handler)
      (push (cons source handler) nelisp-mcu-avr-irq-handlers)))
  nil)

(defun nelisp-mcu-avr-irq-vector (source device)
  "Return SOURCE's vector number on DEVICE, or signal for unknown entries."
  (or (alist-get device (cdr (assq source nelisp-mcu-avr-irq-sources)))
      (error "No AVR vector for %S on %S" source device)))

(defun nelisp-mcu-avr-irq-emit-stub (asm source base)
  "Emit SOURCE's deferred AVR ISR stub into ASM.
The backend supplies the actual ring labels and device-specific vector table.
This metadata helper returns the source ID and required clobber-save set."
  (unless (assq source nelisp-mcu-avr-irq-sources)
    (error "Unsupported AVR IRQ source: %S" source))
  ;; Hardware stubs preserve the entire compiler-clobbered register set and
  ;; SREG. The backend reserves r2:r3 for the ring cursor and r4 for overflow.
  (let ((id (1+ (cl-position source (mapcar #'car nelisp-mcu-avr-irq-sources)))))
    (nelisp-mcu-avr-label asm (intern (format "mcu-irq-isr-%s" source)))
    (nelisp-mcu-avr-push asm 0)
    (nelisp-mcu-avr-in asm 0 63) ; SREG
    (nelisp-mcu-avr-push asm 0)
    (dolist (r '(1 16 17 18 19 20 21 22 23 24 25 26 27 30 31))
      (nelisp-mcu-avr-push asm r))
    (nelisp-mcu-avr-ldi asm 18 id)
    (nelisp-mcu-avr-avr-irq-enqueue asm base)
    (nelisp-mcu-avr-label asm (intern (format "mcu-irq-restore-%s" source)))
    (dolist (r '(31 30 27 26 25 24 23 22 21 20 19 18 17 16 1))
      (nelisp-mcu-avr-pop asm r))
    (nelisp-mcu-avr-pop asm 0)
    (nelisp-mcu-avr-out asm 63 0)
    (nelisp-mcu-avr-pop asm 0)
    (nelisp-mcu-avr-reti asm)))

(defun nelisp-mcu-avr-avr-irq-enqueue (asm base)
  "Emit bounded IRQ ring enqueue into ASM using SRAM BASE.
Layout is head, tail, overflow, then 16 byte slots. Keep one slot empty."
  (let ((full (make-symbol "irq-ring-full"))
        (store (make-symbol "irq-ring-store"))
        (done (make-symbol "irq-ring-done")))
    (nelisp-mcu-avr-lds asm 19 base)       ; head
    (nelisp-mcu-avr-mov asm 20 19)
    (nelisp-mcu-avr-irq--inc asm 20)
    (nelisp-mcu-avr-irq--andi asm 20 15)
    (nelisp-mcu-avr-lds asm 21 (1+ base)) ; tail
    (nelisp-mcu-avr-cp asm 20 21)
    (nelisp-mcu-avr-breq asm full)
    (nelisp-mcu-avr-sts asm base 20)
    (nelisp-mcu-avr-ldi asm 30 (logand (+ base 3) 255))
    (nelisp-mcu-avr-ldi asm 31 (ash (+ base 3) -8))
    (nelisp-mcu-avr-add asm 30 19)
    (nelisp-mcu-avr-ldi asm 21 0)
    (nelisp-mcu-avr-adc asm 31 21)
    (nelisp-mcu-avr-st asm 'z 18)
    (nelisp-mcu-avr-rjmp asm done)
    (nelisp-mcu-avr-label asm full)
    (nelisp-mcu-avr-ldi asm 20 1)
    (nelisp-mcu-avr-sts asm (+ base 2) 20)
    (nelisp-mcu-avr-label asm done)))

(defun nelisp-mcu-avr-irq-init (asm base)
  "Emit IRQ ring initialization at SRAM BASE in ASM."
  (dotimes (i 3)
    (nelisp-mcu-avr-ldi asm 16 0)
    (nelisp-mcu-avr-sts asm (+ base i) 16)))

(defun nelisp-mcu-avr-irq-dequeue (asm base)
  "Emit one foreground dequeue from SRAM BASE; return ID in r24 (zero empty)."
  (let ((empty (make-symbol "irq-empty")) (done (make-symbol "irq-dequeue-done")))
    (nelisp-mcu-avr-lds asm 18 base)
    (nelisp-mcu-avr-lds asm 19 (1+ base))
    (nelisp-mcu-avr-cp asm 18 19)
    (nelisp-mcu-avr-breq asm empty)
    (nelisp-mcu-avr-ldi asm 30 (logand (+ base 3) 255))
    (nelisp-mcu-avr-ldi asm 31 (ash (+ base 3) -8))
    (nelisp-mcu-avr-add asm 30 19)
    (nelisp-mcu-avr-ldi asm 20 0)
    (nelisp-mcu-avr-adc asm 31 20)
    (nelisp-mcu-avr-ld asm 24 'z)
    (nelisp-mcu-avr-irq--inc asm 19)
    (nelisp-mcu-avr-irq--andi asm 19 15)
    (nelisp-mcu-avr-sts asm (1+ base) 19)
    (nelisp-mcu-avr-rjmp asm done)
    (nelisp-mcu-avr-label asm empty)
    (nelisp-mcu-avr-ldi asm 24 0)
    (nelisp-mcu-avr-label asm done)))

(defun nelisp-mcu-avr-irq-emit-dispatch (asm base declarations emit-handler)
  "Emit bounded foreground dispatch for DECLARATIONS using EMIT-HANDLER.
EMIT-HANDLER is called as (ASM SOURCE HANDLER) and emits the normal AOT
handler invocation. Return value is a tagged fixnum count in r24:r25."
  (let ((loop 'mcu-irq-dispatch-loop) (finish 'mcu-irq-dispatch-finish))
    (nelisp-mcu-avr-label asm 'mcu-irq-dispatch)
    ;; Raw count in r22:r23; decrementing bound prevents a busy IRQ source
    ;; from extending a single foreground poll indefinitely.
    (nelisp-mcu-avr-ldi asm 22 15)
    (nelisp-mcu-avr-ldi asm 23 0)
    (nelisp-mcu-avr-label asm loop)
    (nelisp-mcu-avr-irq-dequeue asm base)
    (nelisp-mcu-avr-cpi asm 24 0)
    (let ((ready (make-symbol "irq-ready")))
      (nelisp-mcu-avr-brne asm ready)
      (nelisp-mcu-avr-jmp asm finish)
      (nelisp-mcu-avr-label asm ready))
    ;; Save raw event ID and remaining count across arbitrary Lisp handler.
    (nelisp-mcu-avr-push asm 22) (nelisp-mcu-avr-push asm 23)
    (let ((unknown 'mcu-irq-dispatch-unknown) (next 'mcu-irq-dispatch-next))
      (dolist (entry declarations)
        (pcase-let ((`(,source . ,handler) entry))
          (let ((skip (make-symbol "irq-handler-skip")))
            (nelisp-mcu-avr-cpi asm 24 (1+ (cl-position source (mapcar #'car nelisp-mcu-avr-irq-sources))))
            (nelisp-mcu-avr-brne asm skip)
            (funcall emit-handler asm source handler)
            (nelisp-mcu-avr-rjmp asm next)
            (nelisp-mcu-avr-label asm skip))))
      (nelisp-mcu-avr-label asm unknown)
      (nelisp-mcu-avr-label asm next))
    (nelisp-mcu-avr-pop asm 23) (nelisp-mcu-avr-pop asm 22)
    (nelisp-mcu-avr-irq--dec asm 22)
    (nelisp-mcu-avr-breq asm finish)
    (nelisp-mcu-avr-jmp asm loop)
    (nelisp-mcu-avr-label asm finish)
    ;; 16-bit raw count = 15 - remaining, encoded as tagged fixnum.
    (nelisp-mcu-avr-ldi asm 24 15)
    (nelisp-mcu-avr-sub asm 24 22)
    (nelisp-mcu-avr-ldi asm 25 0)
    (nelisp-mcu-avr-sbc asm 25 23)
    (nelisp-mcu-avr-mov asm 23 24)
    (nelisp-mcu-avr-mov asm 24 25)
    (nelisp-mcu-avr-add asm 23 23)
    (nelisp-mcu-avr-adc asm 24 24)
    (nelisp-mcu-avr-add asm 23 23)
    (nelisp-mcu-avr-adc asm 24 24)
    (nelisp-mcu-avr--imm asm #x6000 23 2)
    (nelisp-mcu-avr-ldi asm 25 0)
    ;; Correct return is in r24:r25; low tagged byte currently in r23.
    (nelisp-mcu-avr-mov asm 24 23)
    (nelisp-mcu-avr-ret asm)))

(provide 'nelisp-mcu-avr-irq)
;;; nelisp-mcu-avr-irq.el ends here
