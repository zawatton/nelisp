;;; dump-function-tiers.el --- Read-only census of live dump callables -*- lexical-binding: t; -*-

;; Load after nemacs-runtime-dump-reinit in each of the two pinned dumps.
;; TSV: name, effective tier, selector, definition owner. No registration or
;; function-cell mutation: a pending countdown or `none' is not an FX record.
(mapatoms
 (lambda (name)
   (when (fboundp name)
     (let* ((fn (symbol-function name))
            (fn (if (eq (car-safe fn) 'macro) (cdr fn) fn))
            (fn (if (fboundp 'advice--cd*r) (advice--cd*r fn) fn))
            (source (ignore-errors (nelisp--closure-cons fn)))
            (state (and (eq (car-safe source) 'closure)
                        (gethash (nthcdr 3 source) nelisp--fx-table)))
            (selector (and (vectorp state) (aref state 1)))
            (tier (cond ((byte-code-function-p fn) 'bytecode)
                        ((and (integerp selector) (<= selector -16)) 'native-fxir)
                        ((memq selector '(-2 -3)) 'native-leaf)
                        ((vectorp state) 'fx-vm)
                        ((eq (car-safe source) 'closure) 'source)
                        ((symbolp fn) 'alias)
                        (t (type-of fn)))))
       (princ (format "%s\t%s\t%S\t%s\n" name tier selector
                      (or (symbol-file name 'defun) "-")))))))
