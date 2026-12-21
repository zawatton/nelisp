;;; Hybrid UART console with a timer-driven LED interval.
(nelisp-mcu-defglobal blink-interval 4)
(nelisp-mcu-defglobal blink-elapsed 0)

(defun led-on ()
  (nelisp-mcu-reg-bit-set 'PORTB 'LED-BIT))

(defun led-off ()
  (nelisp-mcu-reg-bit-clear 'PORTB 'LED-BIT))

(defun set-blink-interval (interval)
  (if (> interval 0)
      (setq blink-interval interval)
    (mcu-repl-fail 'args-out-of-range)))

(defun blink ()
  (if (nelisp-mcu-reg-bit-p 'PORTB 'LED-BIT)
      (led-off)
    (led-on)))

(defun timer0-overflow-handler (event)
  (setq blink-elapsed (+ blink-elapsed 1))
  (if (>= blink-elapsed blink-interval)
      (progn
        (setq blink-elapsed 0)
        (blink))
    nil))

(nelisp-mcu-publish led-on led-off blink set-blink-interval)
(nelisp-mcu-defirq timer0-ovf timer0-overflow-handler)

(nelisp-mcu-reg-bit-set 'DDRB 'LED-BIT)
(nelisp-mcu-reg-write 'TCCR0A 0)
(nelisp-mcu-reg-write 'TCNT0 0)
(nelisp-mcu-reg-write 'TCCR0B 5)
(nelisp-mcu-reg-write 'TIMSK0 1)
(nelisp-mcu-console-run)
