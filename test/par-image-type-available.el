;;; -*- lexical-binding: t; -*-
;; GNU X supports the same built-in bitmap types. Optional codecs advertise
;; a potential type and report runtime availability through initialization.
(require 'image)
(dolist (type '(png jpeg gif svg webp xpm xbm pbm tiff imagemagick postscript unknown-image))
  (let* ((member (and (memq type (and (boundp 'image-types) image-types)) t))
         (init (and (fboundp 'init-image-library) (init-image-library type)))
         (available (image-type-available-p type)))
    (princ (format "%-14s %S %S\n" type member
                   (if (memq type '(png jpeg gif svg))
                       (and (eq available init) (memq available '(t nil)) t)
                     (and available init))))))
