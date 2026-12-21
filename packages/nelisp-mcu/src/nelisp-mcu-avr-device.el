;;; nelisp-mcu-avr-device.el --- AVR board descriptors -*- lexical-binding: t; -*-
(require 'cl-lib)

;; Datasheet sections: AVR Memories, Memory Size Summary, I/O Memory.
(defconst nelisp-mcu-avr-devices
  ;; RAMEND is inclusive; SRAM capacity includes that final address.
  ;; Bootloader reserves: Uno optiboot, Mega stk500v2.
  ;; Datasheet sections: Memory Size Summary, SRAM Data Memory, Interrupts,
  ;; I/O Memory, and Electrical Characteristics (clock limits).
  '((uno :mcu atmega328p :clock-hz 16000000 :vector-slot-bytes 4
         :programmer arduino :baud 115200 :flash #x8000 :sram-start #x100 :ramend #x8ff :vectors 26
         :boot-reserve 512 :sp-low #x3d :sp-high #x3e :sreg #x3f
         :ddrb 4 :portb 5 :pinb 3 :led-bit 5 :rampz nil :eind nil)
    (mega :mcu atmega2560 :clock-hz 16000000 :vector-slot-bytes 4
          :programmer wiring :baud 115200 :flash #x40000 :sram-start #x200 :ramend #x21ff :vectors 57
          :boot-reserve 8192 :sp-low #x3d :sp-high #x3e :sreg #x3f
          :ddrb 4 :portb 5 :pinb 3 :led-bit 7 :rampz #x3b :eind #x3c)))
(defun nelisp-mcu-avr-device (name)
  (let ((entry (assq name nelisp-mcu-avr-devices)))
    (unless entry (error "Unknown AVR device %S" name)) (cdr entry)))
(defun nelisp-mcu-avr-check-layout (name flash-bytes sram-bytes)
  (let* ((d (nelisp-mcu-avr-device name)) (f (- (plist-get d :flash) (plist-get d :boot-reserve)))
         (s (+ 1 (- (plist-get d :ramend) (plist-get d :sram-start)))))
    (unless (and (integerp flash-bytes) (integerp sram-bytes)
                 (<= 0 flash-bytes f) (<= 0 sram-bytes s))
      (error "AVR layout exceeds budget (%d/%d flash, %d/%d SRAM)" flash-bytes f sram-bytes s)) t))
(provide 'nelisp-mcu-avr-device)
