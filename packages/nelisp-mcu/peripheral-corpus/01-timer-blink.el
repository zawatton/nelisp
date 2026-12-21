;;; -*- lexical-binding: t; -*-
;; Timer0 overflow is recorded in the ISR and toggled from deferred Lisp.
(defun timer-blink-handler (source)
  (if (nelisp-mcu-reg-bit-p 'PORTB 'LED-BIT)
      (nelisp-mcu-reg-bit-clear 'PORTB 'LED-BIT)
    (nelisp-mcu-reg-bit-set 'PORTB 'LED-BIT)))
(nelisp-mcu-reg-write 'TCCR0A 0)
(nelisp-mcu-reg-write 'TCNT0 0)
(nelisp-mcu-reg-write 'TCCR0B 5)
(nelisp-mcu-reg-bit-set 'TIMSK0 'TOIE0)
(nelisp-mcu-defirq timer0-ovf timer-blink-handler)
(nelisp-mcu-reg-bit-set 'DDRB 'LED-BIT)
(nelisp-mcu-sei)
(while t (nelisp-mcu-dispatch))
