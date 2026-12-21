;;; -*- lexical-binding: t; -*-
;; OC0A PWM is PD6 on Uno and PB7 on Mega. Each duty value is held for
;; 3000 loop iterations so a VCD capture sees a stable PWM plateau.
(defun pwm-sweep-delay (count)
  (while (> count 0) (setq count (- count 1))))
(nelisp-mcu-reg-bit-set 'PWM-DDR 'PWM-BIT)
(nelisp-mcu-reg-write 'TCCR0A 131)
(nelisp-mcu-reg-write 'TCCR0B 1)
(let ((duty 0) (step 1))
  (while t
    (nelisp-mcu-reg-write 'OCR0A duty)
    (pwm-sweep-delay 3000)
    (setq duty (+ duty step))
    (when (or (= duty 255) (= duty 0)) (setq step (- 0 step)))))
