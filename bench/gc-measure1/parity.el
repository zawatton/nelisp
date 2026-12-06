;;; parity.el --- Probe public GC controls -*- lexical-binding: t; -*-

(princ (format "G0-PARITY initial messages-bound=%S default=%S\n"
               (boundp 'garbage-collection-messages)
               (and (boundp 'garbage-collection-messages)
                    garbage-collection-messages)))
(dolist (messages '(nil t))
  (let ((garbage-collection-messages messages)
        (count (and (boundp 'gcs-done) gcs-done))
        (elapsed (and (boundp 'gc-elapsed) gc-elapsed)))
    (princ (format "G0-PARITY begin messages=%S count=%S elapsed=%S\n"
                   messages count elapsed))
    (garbage-collect)
    (princ (format "G0-PARITY end messages=%S count=%S elapsed=%S\n"
                   messages gcs-done gc-elapsed))))
