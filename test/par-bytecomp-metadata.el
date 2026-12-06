;;; par-bytecomp-metadata.el --- Compiler metadata for live providers -*- lexical-binding: t; -*-

(require 'bytecomp)
(require 'byte-opt)

(let ((constants (aref (byte-compile '(lambda (regexp text)
                                       (string-match-p regexp text))) 2)))
  (prin1 (list (and (function-get 'string-match-p 'byte-optimizer) t)
               (and (memq 'string-match (append constants nil)) t)
               (memq 'string-match-p (append constants nil))))
  (terpri))

(defvar par-bytecomp-metadata-special nil)
(let ((static '(add-to-list 'par-bytecomp-metadata-list 'one))
      (dynamic '(add-to-list 'par-bytecomp-metadata-special 'one)))
  (prin1 (list (and (function-get 'add-to-list 'compiler-macro) t)
               (equal static (macroexpand-all static))
               (equal dynamic (macroexpand-all dynamic))))
  (terpri))

(prin1 (symbol-function 'purecopy))
(terpri)
(prin1 (list (boundp 'values)
             (special-variable-p 'values)
             (special-variable-p 'par-bytecomp-metadata-special)))
(terpri)
