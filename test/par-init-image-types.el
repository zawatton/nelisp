;;; -*- lexical-binding: t; -*-
;; GNU reference: X-enabled GNU Emacs 31.1.
(require 'image)
(defmacro row (name form)
  `(princ (format "%-36s %S\n" ,name
                  (condition-case err ,form (error (list 'ERR (car err)))))))
(let ((xbm "#define sample_width 8\n#define sample_height 1\nstatic unsigned char sample_bits[] = {0x55};\n"))
  (row "I1 detects real XBM data" (image-type-from-data xbm))
  (row "I2 explicit XBM data" (car (create-image xbm 'xbm t)))
  (row "I3 detected XBM data" (plist-get (cdr (create-image xbm nil t)) :data))
  (row "I4 unknown explicit type" (create-image xbm 'foo-type t))
  (row "I5 unrecognized data" (create-image "unrecognized image" nil t)))
