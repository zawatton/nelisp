;;; par-cxelisp1-finalizer-visible.el --- generator finalizer prerequisite -*- lexical-binding: t; -*-
(require 'generator)
(prin1 (list 'make-finalizer (fboundp 'make-finalizer)))
(terpri)
