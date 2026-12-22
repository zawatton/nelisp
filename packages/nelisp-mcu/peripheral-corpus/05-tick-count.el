;;; -*- lexical-binding: t; -*-
;; Timer0 compare events are counted by foreground dispatch. Print each
;; four-event milestone and finish after sixteen ticks.
(defun tick-count-handler (source) nil)
(nelisp-mcu-defirq timer0-compa tick-count-handler)
(let ((ticks 0) (next 4))
  (nelisp-mcu-reg-write 'OCR0A 249)
  (nelisp-mcu-reg-bit-set 'TCCR0A 'WGM01)
  (nelisp-mcu-reg-write 'TCCR0B 5)
  (nelisp-mcu-reg-bit-set 'TIMSK0 'OCIE0A)
  (nelisp-mcu-sei)
  (while (< ticks 16)
    (setq ticks (+ ticks (nelisp-mcu-dispatch)))
    (when (>= ticks next)
      (nelisp-mcu-print ticks)
      (setq next (+ next 4))))
  (nelisp-mcu-done))
