;;; nelisp-mcu-avr-literals.el --- AVR flash literals -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'nelisp-mcu-avr-asm)

(cl-defstruct (nelisp-mcu-avr-literals (:constructor nelisp-mcu-avr-literals-create))
  (bytes (unibyte-string)) (entries nil) (values nil) (static-base 0)
  (next-symbol-id 2) (string-count 0))

(defun nelisp-mcu-avr-literals--ascii (text)
  "Encode TEXT as ASCII, rejecting non-ASCII."
  (unless (and (stringp text) (cl-every (lambda (c) (< c 128)) text))
    (error "Non-ASCII MCU flash literal"))
  (string-as-unibyte text))

(defun nelisp-mcu-avr-literals-add (pool object)
  "Add OBJECT to flash literal POOL; return its byte-address label.
Strings are stored as ASCII escaped text followed by NUL and even padding."
  (or (cdr (assq object (nelisp-mcu-avr-literals-entries pool)))
      (let* ((label (make-symbol "mcu-flash-literal"))
             (text (let ((print-escape-newlines t)
                         (print-escape-control-characters t))
                     (prin1-to-string object)))
             (raw (nelisp-mcu-avr-literals--ascii text))
             (start (length (nelisp-mcu-avr-literals-bytes pool)))
             (blob (concat raw (unibyte-string 0))))
        (when (= (% (length blob) 2) 1) (setq blob (concat blob (unibyte-string 0))))
        (setf (nelisp-mcu-avr-literals-bytes pool)
              (concat (nelisp-mcu-avr-literals-bytes pool) blob))
        (push (cons object (cons label start)) (nelisp-mcu-avr-literals-entries pool))
        (cons label start))))

(defun nelisp-mcu-avr-literals-value (pool object)
  "Assign OBJECT a stable tagged value in POOL.
String values point one byte past their four-byte SRAM header; symbols use IDs."
  (let ((word (cdr (assq object (nelisp-mcu-avr-literals-values pool)))))
    (unless word
      (nelisp-mcu-avr-literals-add pool object)
      (setq word
            (if (stringp object)
                (prog1 (+ (nelisp-mcu-avr-literals-static-base pool)
                          (* 4 (nelisp-mcu-avr-literals-string-count pool)) 1)
                  (setf (nelisp-mcu-avr-literals-string-count pool)
                        (1+ (nelisp-mcu-avr-literals-string-count pool))))
              (* 4 (prog1 (nelisp-mcu-avr-literals-next-symbol-id pool)
                     (setf (nelisp-mcu-avr-literals-next-symbol-id pool)
                           (1+ (nelisp-mcu-avr-literals-next-symbol-id pool)))))))
      (push (cons object word) (nelisp-mcu-avr-literals-values pool)))
    word))

(defun nelisp-mcu-avr-literals-static-size (pool)
  "Return SRAM header bytes required by POOL's string literals."
  (* 4 (nelisp-mcu-avr-literals-string-count pool)))

(defun nelisp-mcu-avr-literals-init (a pool base)
  "Emit SRAM initialization of POOL string headers at absolute BASE address."
  (setf (nelisp-mcu-avr-literals-static-base pool) base)
  (let ((offset 0))
    (dolist (entry (reverse (nelisp-mcu-avr-literals-entries pool)))
      (when (stringp (car entry))
        (nelisp-mcu-avr-ldi a 16 1) (nelisp-mcu-avr-sts a (+ base offset) 16)
        (nelisp-mcu-avr-ldi-address a 22 (cadr entry))
        (dolist (r '(22 23 24))
          (nelisp-mcu-avr-sts a (+ base offset 1 (- r 22)) r))
        (setq offset (+ offset 4)))))
  a)

(defun nelisp-mcu-avr-literals-emit-render (a pool device)
  "Emit the string and symbol renderer for POOL on DEVICE."
  (let ((string-label (make-symbol "literal-string"))
        (symbol-label (make-symbol "literal-symbol")))
    (nelisp-mcu-avr-label a 'mcu-render-literal)
    (nelisp-mcu-avr-movw a 30 24)
    (nelisp-mcu-avr-subi a 30 1) (nelisp-mcu-avr-sbci a 31 0)
    (nelisp-mcu-avr-ld a 16 'z 'postinc)
    (nelisp-mcu-avr-cpi a 16 1)
    (nelisp-mcu-avr-breq a string-label)
    (nelisp-mcu-avr-rjmp a symbol-label)
    (nelisp-mcu-avr-label a string-label)
    (nelisp-mcu-avr-ld a 22 'z 'postinc)
    (nelisp-mcu-avr-ld a 23 'z 'postinc)
    (nelisp-mcu-avr-ld a 24 'z)
    (nelisp-mcu-avr-jmp a 'mcu-print-flash)
    (nelisp-mcu-avr-label a symbol-label)
    (dolist (entry (nelisp-mcu-avr-literals-values pool))
      (unless (stringp (car entry))
        (let ((next (make-symbol "literal-next"))
              (match (make-symbol "literal-match"))
              (skip (make-symbol "literal-skip"))
              (word (cdr entry)) (label (cadr (assq (car entry) (nelisp-mcu-avr-literals-entries pool)))))
          (nelisp-mcu-avr-cpi a 24 (logand word 255))
          (nelisp-mcu-avr-brne a next)
          (nelisp-mcu-avr-cpi a 25 (logand (ash word -8) 255))
          (nelisp-mcu-avr-breq a match)
          (nelisp-mcu-avr-label a next)
          (nelisp-mcu-avr-rjmp a skip)
          (nelisp-mcu-avr-label a match)
          (nelisp-mcu-avr-ldi-address a 22 label)
          (nelisp-mcu-avr-jmp a 'mcu-print-flash)
          (nelisp-mcu-avr-label a skip))))
    (nelisp-mcu-avr-jmp a 'mcu-type-error))
  (nelisp-mcu-avr-literals-emit-print-string a device)
  a)

(defun nelisp-mcu-avr-literals-emit-pointer (a destination label)
  "Load byte address LABEL into DESTINATION register pair using AVR LDI."
  (nelisp-mcu-avr-ldi-address a destination label))

(defun nelisp-mcu-avr-literals-emit-reader (a device)
  "Emit a byte reader taking a 24-bit flash address in r22:r24.
The return byte is in r24. UART/printer code can consume it."
  (nelisp-mcu-avr-label a 'mcu-flash-byte)
  (nelisp-mcu-avr-movw a 30 22)
  (if (eq device 'mega)
      (progn (nelisp-mcu-avr-mov a 16 24)
             (nelisp-mcu-avr-out a #x3b 16)
             (nelisp-mcu-avr-elpm a 24 t))
    (nelisp-mcu-avr-lpm a 24 t))
  (nelisp-mcu-avr-ret a))

(defun nelisp-mcu-avr-literals-emit-bytes (a pool label)
  "Emit POOL's bytes at LABEL, including an even trailing pad if required."
  (let ((bytes (nelisp-mcu-avr-literals-bytes pool)))
    (nelisp-mcu-avr-label a label)
    (let ((entries (sort (copy-sequence (nelisp-mcu-avr-literals-entries pool))
                         (lambda (x y) (< (cddr x) (cddr y)))))
          (pos 0))
      (dolist (entry entries)
        (let ((offset (cddr entry)))
          (while (< pos offset)
            (let ((lo (aref bytes pos)) (hi (if (< (1+ pos) (length bytes)) (aref bytes (1+ pos)) 0)))
              (nelisp-mcu-avr-emit-word a (+ lo (ash hi 8))) (setq pos (+ pos 2))))
          (nelisp-mcu-avr-label a (cadr entry))))
      (while (< pos (length bytes))
        (nelisp-mcu-avr-emit-word a (+ (aref bytes pos)
                                       (ash (if (< (1+ pos) (length bytes)) (aref bytes (1+ pos)) 0) 8)))
        (setq pos (+ pos 2))))
  a))

(defun nelisp-mcu-avr-literals-emit-print-string (a device)
  "Emit UART printing of a NUL-terminated flash string at r22:r24."
  (nelisp-mcu-avr-label a 'mcu-print-flash)
  (let ((loop (make-symbol "flash-print-loop")) (done (make-symbol "flash-print-done")))
    (nelisp-mcu-avr-movw a 30 22)
    (when (eq device 'mega)
      (nelisp-mcu-avr-mov a 16 24) (nelisp-mcu-avr-out a #x3b 16))
    (nelisp-mcu-avr-label a loop)
    (if (eq device 'mega) (nelisp-mcu-avr-elpm a 24 t) (nelisp-mcu-avr-lpm a 24 t))
    (nelisp-mcu-avr-cpi a 24 0) (nelisp-mcu-avr-breq a done)
    (nelisp-mcu-avr-call a 'mcu-uart-byte) (nelisp-mcu-avr-rjmp a loop)
    (nelisp-mcu-avr-label a done) (nelisp-mcu-avr-ret a)))

(provide 'nelisp-mcu-avr-literals)
;;; nelisp-mcu-avr-literals.el ends here
