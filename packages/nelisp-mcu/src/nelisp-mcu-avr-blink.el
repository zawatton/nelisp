;;; nelisp-mcu-avr-blink.el --- AVR Stage A1 reset and blink -*- lexical-binding: t; -*-
(require 'nelisp-mcu-avr-device)
(require 'nelisp-mcu-ihex)
(require 'nelisp-mcu-avr-asm)

(defconst nelisp-mcu-avr-blink-delay-count 50000)

(defun nelisp-mcu-avr-emit-blink (device &rest options)
  "Emit checked Stage A1 startup and blink firmware for DEVICE."
  (let* ((d (nelisp-mcu-avr-device device))
         (bit (or (plist-get options :led-bit) (plist-get d :led-bit)))
         (a (nelisp-mcu-avr-asm-create)) (nv (plist-get d :vectors))
         (slot (* 4 nv)) (sram (plist-get d :sram-start))
         (flash-limit (- (plist-get d :flash) (plist-get d :boot-reserve))))
    (unless (and (integerp bit) (<= 0 bit 7)) (error "Bad LED bit: %S" bit))
    ;; Datasheet: Interrupt Vectors and Reset, AVR Memories, I/O Memory.
    ;; All vector entries are four-byte JMP slots; unused vectors halt safely.
    (dotimes (i nv)
      (if (= i 0) (nelisp-mcu-avr-jmp a 'reset)
        (nelisp-mcu-avr-jmp a 'safe)))
    (nelisp-mcu-avr-label a 'reset)
    (nelisp-mcu-avr-cli a)
    (nelisp-mcu-avr-sub a 1 1) ; ABI zero register r1
    (nelisp-mcu-avr-out a (plist-get d :sreg) 1)
    (nelisp-mcu-avr-ldi a 16 (ash (plist-get d :ramend) -8))
    (nelisp-mcu-avr-out a (plist-get d :sp-high) 16)
    (nelisp-mcu-avr-ldi a 16 (logand (plist-get d :ramend) 255))
    (nelisp-mcu-avr-out a (plist-get d :sp-low) 16)
    ;; Z addresses flash; X addresses SRAM. Mega uses ELPM/RAMPZ.
    (nelisp-mcu-avr-ldi-address a 28 'data_flash)
    (when (plist-get d :rampz) (nelisp-mcu-avr-out a (plist-get d :rampz) 30))
    (nelisp-mcu-avr-mov a 30 28) (nelisp-mcu-avr-mov a 31 29)
    (nelisp-mcu-avr-ldi a 26 (logand sram 255))
    (nelisp-mcu-avr-ldi a 27 (ash sram -8))
    (nelisp-mcu-avr-ldi a 24 2) (nelisp-mcu-avr-ldi a 25 0)
    (nelisp-mcu-avr-label a 'copy_data)
    (if (plist-get d :rampz) (nelisp-mcu-avr-elpm a 16 t) (nelisp-mcu-avr-lpm a 16 t))
    (nelisp-mcu-avr-st a 'x 16 'postinc)
    (nelisp-mcu-avr-sbiw a 24 1) (nelisp-mcu-avr-brne a 'copy_data)
    ;; Two BSS bytes immediately follow .data; clear from ABI zero register.
    (nelisp-mcu-avr-ldi a 24 2) (nelisp-mcu-avr-ldi a 25 0)
    (nelisp-mcu-avr-label a 'clear_bss) (nelisp-mcu-avr-st a 'x 1 'postinc)
    (nelisp-mcu-avr-sbiw a 24 1) (nelisp-mcu-avr-brne a 'clear_bss)
    (nelisp-mcu-avr-call a 'main)
    (nelisp-mcu-avr-rjmp a 'safe)
    (nelisp-mcu-avr-label a 'main)
    (nelisp-mcu-avr-cbi a (plist-get d :portb) bit)
    (nelisp-mcu-avr-sbi a (plist-get d :ddrb) bit)
    (nelisp-mcu-avr-ldi a 18 (ash 1 bit))
    (nelisp-mcu-avr-label a 'main_loop)
    (nelisp-mcu-avr-out a (plist-get d :pinb) 18)
    (nelisp-mcu-avr-ldi a 19 8)
    (nelisp-mcu-avr-label a 'delay_outer)
    (nelisp-mcu-avr-lds a 24 sram) (nelisp-mcu-avr-lds a 25 (1+ sram))
    (nelisp-mcu-avr-label a 'delay) (nelisp-mcu-avr-sbiw a 24 1)
    (nelisp-mcu-avr-brne a 'delay)
    (nelisp-mcu-avr-label a 'repeat) (nelisp-mcu-avr-subi a 19 1)
    (nelisp-mcu-avr-brne a 'delay_outer)
    (nelisp-mcu-avr-rjmp a 'main_loop)
    (nelisp-mcu-avr-label a 'safe) (nelisp-mcu-avr-rjmp a 'safe)
    (nelisp-mcu-avr-label a 'data_flash)
    ;; Initialized delay schedule, stored as flash bytes for the startup copy.
    (nelisp-mcu-avr-emit-word a nelisp-mcu-avr-blink-delay-count)
    (let* ((image (nelisp-mcu-avr-resolve a)) (size (length image)))
      (nelisp-mcu-avr-check-layout device size 4)
      (when (> size flash-limit) (error "Firmware exceeds boot-reserved flash"))
      (list :device device :flash image :flash-bytes size :sram-bytes 4
            :entry slot :labels (nelisp-mcu-avr-asm-labels a) :led-bit bit
            ;; LDS pair=4; inner loop=4N-1; SUBI=1; outer BRNE=2; OUT/LDI/RJMP=4.
            :cycles-per-edge (+ (* 8 (+ (* 4 nelisp-mcu-avr-blink-delay-count) 6)) 3)
            :frequency (plist-get d :clock-hz)))))

(defun nelisp-mcu-avr-build-blink (&optional directory)
  "Write UNO and MEGA blink HEX images and maps under DIRECTORY."
  (let ((dir (or directory ".lane-tmp/out/")) results)
    (make-directory dir t)
    (dolist (device '(uno mega))
      (let* ((image (nelisp-mcu-avr-emit-blink device))
             (bytes (plist-get image :flash))
             (labels (plist-get image :labels))
             (desc (nelisp-mcu-avr-device device))
             (flash-limit (- (plist-get desc :flash) (plist-get desc :boot-reserve)))
             (boot-start flash-limit)
             (sram-start (plist-get desc :sram-start))
             (ramend (plist-get desc :ramend))
             (stack (- ramend sram-start 3))
             (prefix (expand-file-name (format "blink-%s" device) dir))
             (hex (nelisp-mcu-ihex-encode (list (cons 0 bytes))))
             (map (format (concat "device %s\nflash-app-region 0x000000..0x%06X capacity=%d\n"
                                  "image-size=%d\nboot-region 0x%06X..0x%06X (%d bytes)\n"
                                  "SRAM 0x%04X..0x%04X\nreset 0x%06X\nvector-table 0x000000 (%d x 4 bytes)\n"
                                  "safe 0x%06X\nmain 0x%06X\n.data load=0x%06X run=0x%04X length=2\n"
                                  ".bss run=0x%04X length=2\nstack-capacity=%d bytes\nsha256 %s\n")
                          device (1- flash-limit) flash-limit (length bytes) boot-start
                          (1- (plist-get desc :flash)) (plist-get desc :boot-reserve)
                          sram-start ramend (gethash 'reset labels) (plist-get desc :vectors)
                          (gethash 'safe labels) (gethash 'main labels) (gethash 'data_flash labels)
                          sram-start (+ sram-start 2) stack (secure-hash 'sha256 bytes))))
        (with-temp-file (concat prefix ".hex") (insert hex))
        (with-temp-file (concat prefix ".map") (insert map))
        (push (list device :hex (concat prefix ".hex") :map (concat prefix ".map")
                    :bytes (length bytes) :sha256 (secure-hash 'sha256 bytes)) results)))
    (nreverse results)))

(provide 'nelisp-mcu-avr-blink)
;;; nelisp-mcu-avr-blink.el ends here
