;;; par-native-compile-relocs.el --- Property-sensitive constant relocation -*- lexical-binding: t; -*-

(require 'comp)

(let* ((code (unibyte-string 192 135))
       (plain (make-byte-code 0 code (vector "a") 1))
       (styled (make-byte-code 0 code (vector (propertize "a" 'face 'bold)) 1))
       (comp-ctxt (make-comp-ctxt))
       (relocs (comp-data-container-idx (comp-ctxt-d-default comp-ctxt)))
       (fixups (comp-ctxt-lambda-fixups-h comp-ctxt)))
  ;; The compiler stores byte-code lambdas here before assigning each
  ;; distinct relocation slot. Includes properties nested in constants.
  (puthash plain t relocs)
  (puthash styled t relocs)
  (puthash plain (make--comp-mvar) fixups)
  (puthash styled (make--comp-mvar) fixups)
  (comp--finalize-relocs)
  (let ((i (gethash plain relocs)) (j (gethash styled relocs)))
    (prin1 (list (equal plain styled)
                 (equal-including-properties plain styled)
                 (and (fixnump i) (fixnump j) (/= i j)))))
  (terpri))
