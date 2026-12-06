;;; -*- lexical-binding: t; -*-
;; GNU reference: Emacs 31.1 configured --without-x.
(require 'image)
(defmacro row (name form)
  `(princ (format "%-36s %S\n" ,name
                  (condition-case err ,form (error (list 'ERR (car err)))))))
(let ((xbm "#define sample_width 8\n#define sample_height 1\nstatic unsigned char sample_bits[] = {0x55};\n"))
  (row "I1 detects real XBM data" (image-type-from-data xbm))
  (row "I2 explicit unsupported XBM data" (create-image xbm 'xbm t))
  (row "I3 detected unsupported XBM data" (create-image xbm nil t))
  (row "I4 unknown explicit type" (create-image xbm 'foo-type t))
  (row "I5 unrecognized data" (create-image "unrecognized image" nil t)))
