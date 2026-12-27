;; -*- lexical-binding: t; -*-
(require 'ucs-normalize)
(let ((decomposed (string-glyph-decompose "àèìòù")))
  (prin1 (list (length (string-to-list decomposed))
               (string-glyph-compose decomposed))))
(terpri)
