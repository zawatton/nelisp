;;; nelisp-mcu-avr-metrics.el --- AVR stack and GC metric emitters -*- lexical-binding: t; -*-

(require 'nelisp-mcu-avr-asm)

(defconst nelisp-mcu-avr-metrics--paint #xa5)

(defun nelisp-mcu-avr-metrics-init (a layout)
  "Paint the reserved CPU stack range described by LAYOUT with #xa5.
LAYOUT supplies :cpu-stack-base and exclusive :cpu-stack-end SRAM addresses."
  (let ((base (plist-get layout :cpu-stack-base))
        (end (plist-get layout :cpu-stack-end))
        (loop (make-symbol "metrics-paint"))
        (done (make-symbol "metrics-painted")))
    (unless (and (integerp base) (integerp end) (< base end)
                 (<= 0 base #xffff) (<= end #x10000))
      (error "Invalid AVR metrics stack range %S..%S" base end))
    ;; X walks [base,end); r18 is the paint byte and r19 the exclusive end.
    (nelisp-mcu-avr-ldi a 26 (logand base #xff))
    (nelisp-mcu-avr-ldi a 27 (ash base -8))
    (nelisp-mcu-avr-ldi a 18 nelisp-mcu-avr-metrics--paint)
    (nelisp-mcu-avr-ldi a 19 (logand end #xff))
    (nelisp-mcu-avr-ldi a 20 (ash end -8))
    (nelisp-mcu-avr-label a loop)
    (nelisp-mcu-avr-cp a 26 19)
    (nelisp-mcu-avr-cpc a 27 20)
    (nelisp-mcu-avr-brcc a done)
    (nelisp-mcu-avr-st a 'x 18 'postinc)
    (nelisp-mcu-avr-rjmp a loop)
    (nelisp-mcu-avr-label a done)
    a))

(defun nelisp-mcu-avr-metrics-stack-watermark (a layout)
  "Emit code returning painted stack bytes in r25:r24.
LAYOUT supplies :cpu-stack-base and :cpu-stack-end; this is the number of
untouched painted bytes at the low end of the reserved stack range."
  (let ((base (plist-get layout :cpu-stack-base))
        (end (plist-get layout :cpu-stack-end))
        (loop (make-symbol "metrics-watermark"))
        (done (make-symbol "metrics-watermark-done")))
    (unless (and (integerp base) (integerp end) (< base end))
      (error "Invalid AVR metrics stack range %S..%S" base end))
    (nelisp-mcu-avr-ldi a 26 (logand base #xff))
    (nelisp-mcu-avr-ldi a 27 (ash base -8))
    (nelisp-mcu-avr-ldi a 24 0) (nelisp-mcu-avr-ldi a 25 0)
    (nelisp-mcu-avr-label a loop)
    (nelisp-mcu-avr-cpi a 27 (ash end -8))
    (let ((bound (make-symbol "metrics-watermark-bound")))
      (nelisp-mcu-avr-brne a bound)
      (nelisp-mcu-avr-cpi a 26 (logand end #xff))
      (nelisp-mcu-avr-brcc a done)
      (nelisp-mcu-avr-label a bound))
    (nelisp-mcu-avr-ld a 18 'x)
    (nelisp-mcu-avr-cpi a 18 nelisp-mcu-avr-metrics--paint)
    (nelisp-mcu-avr-brne a done)
    (nelisp-mcu-avr-subi a 24 #xff)
    (nelisp-mcu-avr-sbci a 25 #xff)
    (nelisp-mcu-avr-subi a 26 #xff)
    (nelisp-mcu-avr-sbci a 27 #xff)
    (nelisp-mcu-avr-rjmp a loop)
    (nelisp-mcu-avr-label a done)
    a))

(defun nelisp-mcu-avr-metrics-init-timer (a layout)
  "Clear six metric bytes at :metrics-base and start Timer1 /64.
Bytes are start low/high, maximum elapsed low/high, and GC count low/high.
Uses r16 and r17 as scratch and leaves them containing 0 and 3."
  (let ((base (plist-get layout :metrics-base)))
    (unless (and (integerp base) (<= 0 base) (<= (+ base 5) #xffff))
      (error "Invalid metrics base %S" base))
    (nelisp-mcu-avr-ldi a 16 0)
    (dotimes (i 6) (nelisp-mcu-avr-sts a (+ base i) 16))
    (nelisp-mcu-avr-sts a #x85 16) ; TCNT1H first for 16-bit write
    (nelisp-mcu-avr-sts a #x84 16) ; TCNT1L commits write
    (nelisp-mcu-avr-ldi a 17 3)
    (nelisp-mcu-avr-sts a #x81 17) ; TCCR1B, /64
    a))

(defun nelisp-mcu-avr-metrics-gc-enter (a layout)
  "Snapshot Timer1 into the start pair at :metrics-base.
Uses r16/r17; AVR requires TCNT1L read before TCNT1H."
  (let ((base (plist-get layout :metrics-base)))
    (unless (integerp base) (error "Invalid metrics base %S" base))
    (nelisp-mcu-avr-lds a 16 #x84)
    (nelisp-mcu-avr-lds a 17 #x85)
    (nelisp-mcu-avr-sts a base 16)
    (nelisp-mcu-avr-sts a (1+ base) 17)
    a))

(defun nelisp-mcu-avr-metrics-gc-exit (a layout)
  "Update maximum elapsed Timer1 ticks and increment the GC count.
Elapsed time is modulo 16 bits. Scratch registers are r16-r19; the caller
must treat them as clobbered."
  (let ((base (plist-get layout :metrics-base))
        (skip (make-symbol "metrics-max-skip")))
    (unless (integerp base) (error "Invalid metrics base %S" base))
    ;; Read low first to latch high, then subtract the saved start pair.
    (nelisp-mcu-avr-lds a 16 #x84)
    (nelisp-mcu-avr-lds a 17 #x85)
    (nelisp-mcu-avr-lds a 18 base)
    (nelisp-mcu-avr-lds a 19 (1+ base))
    (nelisp-mcu-avr-sub a 16 18)
    (nelisp-mcu-avr-sbc a 17 19)
    ;; Compare elapsed against max; retain current max when elapsed <= max.
    (nelisp-mcu-avr-lds a 18 (+ base 2))
    (nelisp-mcu-avr-lds a 19 (+ base 3))
    (nelisp-mcu-avr-cp a 18 16)
    (nelisp-mcu-avr-cpc a 19 17)
    (nelisp-mcu-avr-brcc a skip)
    (nelisp-mcu-avr-sts a (+ base 2) 16)
    (nelisp-mcu-avr-sts a (+ base 3) 17)
    (nelisp-mcu-avr-label a skip)
    (nelisp-mcu-avr-lds a 16 (+ base 4))
    (nelisp-mcu-avr-lds a 17 (+ base 5))
    (nelisp-mcu-avr-subi a 16 #xff)
    (nelisp-mcu-avr-sbci a 17 #xff)
    (nelisp-mcu-avr-sts a (+ base 4) 16)
    (nelisp-mcu-avr-sts a (+ base 5) 17)
    a))

(defun nelisp-mcu-avr-metrics--uart-char (a reg)
  "Emit byte in REG through the runtime UART byte routine."
  (nelisp-mcu-avr-mov a 24 reg)
  (nelisp-mcu-avr-call a 'mcu-uart-byte)
  a)

(defun nelisp-mcu-avr-metrics--emit-hex16 (a low high)
  "Print registers HIGH:LOW as four uppercase hexadecimal digits.
Clobbers r18-r21; preserves LOW and HIGH."
  (let ((saved-low 22) (saved-high 23))
    (nelisp-mcu-avr-mov a saved-low low)
    (nelisp-mcu-avr-mov a saved-high high)
    (dotimes (n 4)
      (let ((shift (make-symbol "metrics-hex-shift"))
            (digit (make-symbol "metrics-hex-digit")))
        (nelisp-mcu-avr-mov a 18 saved-high)
        (when (>= n 2) (nelisp-mcu-avr-mov a 18 saved-low))
        (dotimes (_ (if (memq n '(0 2)) 4 0))
          (nelisp-mcu-avr-emit-word a (+ #x9406 (ash 18 4))))
        (nelisp-mcu-avr-emit-word a #x702f) ; andi r18,0x0f
        (nelisp-mcu-avr-cpi a 18 10)
        (nelisp-mcu-avr-brcs a digit)
        (nelisp-mcu-avr-subi a 18 10)
        (nelisp-mcu-avr-ldi a 19 ?A)
        (nelisp-mcu-avr-add a 18 19)
        (nelisp-mcu-avr-rjmp a shift)
        (nelisp-mcu-avr-label a digit)
        (nelisp-mcu-avr-ldi a 19 ?0)
        (nelisp-mcu-avr-add a 18 19)
        (nelisp-mcu-avr-label a shift)
        (nelisp-mcu-avr-mov a 20 18)
        (nelisp-mcu-avr-mov a 18 20)
        (nelisp-mcu-avr-metrics--uart-char a 18)))
    a))

(defun nelisp-mcu-avr-metrics-emit (a layout)
  "Emit callable `mcu-stats' routine using LAYOUT.
It prints `MCU-STATS STACK GC MAX-TICKS' with 4-digit uppercase hex values
and LF as CRLF. Timer1 ticks represent 64 CPU cycles with the configured /64
prescaler. Preserves r28:r29 and clobbers r16-r23."
  (let ((base (plist-get layout :metrics-base))
        (size (- (plist-get layout :cpu-stack-end)
                 (plist-get layout :cpu-stack-base))))
    (unless (and (integerp base) (integerp size) (> size 0))
      (error "Invalid metrics layout %S" layout))
    (nelisp-mcu-avr-label a 'mcu-stats)
    (nelisp-mcu-avr-push a 28)
    (nelisp-mcu-avr-push a 29)
    (nelisp-mcu-avr-push a 26) (nelisp-mcu-avr-push a 27)
    (nelisp-mcu-avr-metrics-stack-watermark a layout)
    ;; stack used = reserved size - untouched count
    (nelisp-mcu-avr-ldi a 18 (logand size #xff))
    (nelisp-mcu-avr-ldi a 19 (ash size -8))
    (nelisp-mcu-avr-sub a 18 24) (nelisp-mcu-avr-sbc a 19 25)
    (nelisp-mcu-avr-mov a 20 18) (nelisp-mcu-avr-mov a 21 19)
    (dolist (ch '(77 67 85 45 83 84 65 84 83 32)) (nelisp-mcu-avr-ldi a 18 ch) (nelisp-mcu-avr-metrics--uart-char a 18))
    (nelisp-mcu-avr-metrics--emit-hex16 a 20 21)
    (nelisp-mcu-avr-ldi a 18 32) (nelisp-mcu-avr-metrics--uart-char a 18)
    (nelisp-mcu-avr-lds a 20 (+ base 4)) (nelisp-mcu-avr-lds a 21 (+ base 5))
    (nelisp-mcu-avr-metrics--emit-hex16 a 20 21)
    (nelisp-mcu-avr-ldi a 18 32) (nelisp-mcu-avr-metrics--uart-char a 18)
    (nelisp-mcu-avr-lds a 20 (+ base 2)) (nelisp-mcu-avr-lds a 21 (+ base 3))
    (nelisp-mcu-avr-metrics--emit-hex16 a 20 21)
    (nelisp-mcu-avr-ldi a 18 10) (nelisp-mcu-avr-metrics--uart-char a 18)
    (nelisp-mcu-avr-pop a 27) (nelisp-mcu-avr-pop a 26)
    (nelisp-mcu-avr-pop a 29) (nelisp-mcu-avr-pop a 28)
    (nelisp-mcu-avr-ret a)
    a))

(provide 'nelisp-mcu-avr-metrics)
;;; nelisp-mcu-avr-metrics.el ends here
