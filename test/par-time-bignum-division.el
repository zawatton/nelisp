;;; par-time-bignum-division.el --- Integer division oracle -*- lexical-binding: t; -*-

(defvar par-time-division-state #x319ac7d5)

(defun par-time-division-random (limbs)
  "Produce a deterministic unsigned integer from LIMBS 32-bit words."
  (let ((value 0))
    (dotimes (_ limbs value)
      (setq par-time-division-state
            (logand #xffffffff (+ (* 1664525 par-time-division-state)
                                  1013904223)))
      (setq value (logior (ash value 32) par-time-division-state)))))

;; Include the old 2^31 cutoff, the 32-bit limb boundary, genuine bignum
;; divisors above 2^62, and quotients with zero, one or several limbs.
;; Batch the results so a mismatch identifies a block of 100 inputs.
(dotimes (block 100)
  (let (results)
    (dotimes (i 100)
      (let* ((divisor
              (pcase (% i 5)
                (0 (+ (ash 1 31) (- (logand 255 (par-time-division-random 1)) 128)))
                (1 (+ (ash 1 32) (- (logand 255 (par-time-division-random 1)) 128)))
                (2 (+ (ash 1 62) (par-time-division-random 2)))
                (_ (logior (ash 1 64) (par-time-division-random (+ 2 (% i 4)))))))
             (sample (par-time-division-random (+ 1 (% i 8))))
             (numerator
              (pcase (% i 7)
                (0 sample)
                (1 (* sample divisor))
                (2 (1- (* sample divisor)))
                (3 (1+ (* sample divisor)))
                (_ (+ (* sample divisor) (logand sample #xffffffff))))))
        (when (/= (logand i 1) 0) (setq numerator (- numerator)))
        (when (/= (logand i 2) 0) (setq divisor (- divisor)))
        (push (list (/ numerator divisor) (% numerator divisor)
                    (floor numerator divisor) (mod numerator divisor))
              results)))
    (prin1 (list 'division block
                 (secure-hash 'sha256 (prin1-to-string results))))
    (terpri)))
