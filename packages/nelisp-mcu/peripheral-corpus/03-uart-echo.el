;;; -*- lexical-binding: t; -*-
;; RX ISR queues bytes. A full TX queue drops this byte and reports overflow;
;; the foreground dispatcher stays bounded.
(defun uart-echo-handler (source)
  (let ((byte (nelisp-mcu-uart-read)))
    (when byte
      (nelisp-mcu-uart-write byte))))
(nelisp-mcu-defirq uart0-rx uart-echo-handler)
(nelisp-mcu-reg-bit-set 'UCSR0B 'RXEN0)
(nelisp-mcu-reg-bit-set 'UCSR0B 'RXCIE0)
(nelisp-mcu-sei)
(while t (nelisp-mcu-dispatch))
