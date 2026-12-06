;;; -*- lexical-binding: t; -*-
;; GNU reference: Emacs 31.1 configured --without-x, with no image decoders.
(require 'image)
(dolist (type '(png jpeg gif svg webp xpm xbm pbm tiff imagemagick postscript unknown-image))
  (princ (format "%-14s %S %S %S\n" type
                 (and (memq type (and (boundp 'image-types) image-types)) t)
                 (and (fboundp 'init-image-library) (init-image-library type))
                 (image-type-available-p type))))
