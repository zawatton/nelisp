;;; bytecomp-properties.el --- List compilation properties by function -*- lexical-binding: t; -*-

(require 'bytecomp)
(require 'byte-opt)

(let ((properties '(byte-optimizer compiler-macro side-effect-free pure
                    important-return-value byte-compile byte-hunk-handler
                    lisp-indent-function doc-string-elt interactive-only obsolete))
      (print-escape-newlines t)
      (print-escape-control-characters t))
  (mapatoms
   (lambda (name)
     (when (fboundp name)
       (dolist (property properties)
         (let ((value (get name property)))
           (when value
             (princ (format "%S\t%S\t%S\n" name property value)))))))))
