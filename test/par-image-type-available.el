;;; -*- lexical-binding: t; -*-
;; GNU X supports the same built-in bitmap types. The remaining entries
;; are pinned to the codecs available on the NeLisp reader.
(require 'image)
(dolist (type '(png jpeg gif svg webp xpm xbm pbm tiff imagemagick postscript unknown-image))
  (princ (format "%-14s %S %S %S\n" type
                 (and (memq type (and (boundp 'image-types) image-types)) t)
                 (and (fboundp 'init-image-library) (init-image-library type))
                 (image-type-available-p type))))
