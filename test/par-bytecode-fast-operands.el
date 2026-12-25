;;; par-bytecode-fast-operands.el --- Wide operands and branch stack effects -*- lexical-binding: t; -*-

(let ((constants (make-vector 257 nil)))
  (aset constants 256 'wide-constant)
  (prin1 (byte-code (unibyte-string 129 0 1 135) constants 1))
  (terpri))

;; Push a value below 256 filler slots. A wide stack-ref must copy that
;; value. Preserve the copy while discarding the 257 original slots.
(let ((code (concat (unibyte-string 192)
                    (apply #'unibyte-string (make-list 256 193))
                    (unibyte-string 7 0 1 182 255 182 255 182 131 135))))
  (prin1 (byte-code code '[wide-stack-ref filler] 258))
  (terpri))

(dolist (opcode '(131 132 133 134))
  (dolist (condition '(nil t))
    (let ((code (concat (unibyte-string 192 193 opcode 8 0 194 68 135)
                        (if (< opcode 133) (unibyte-string 195) "")
                        (unibyte-string 68 135))))
      (prin1 (list opcode condition
                   (byte-code code (vector 'prefix condition 'miss 'hit) 3)))
      (terpri))))

(defvar par-bytecode-fast-special 'outer)

;; Explicit Bvarbind, Bvarref and Bunbind1 followed by the restored value.
(prin1
 (byte-code (unibyte-string 193 24 8 41 8 68 135)
            '[par-bytecode-fast-special inner] 2))
(terpri)

(prin1 (list
        (catch 'fast-unbind
          (let ((par-bytecode-fast-special 'inner))
            (throw 'fast-unbind par-bytecode-fast-special)))
        par-bytecode-fast-special))
(terpri)
