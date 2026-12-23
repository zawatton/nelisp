;;; par-tprop1-propertize.el --- Copies of strings with intervals -*- lexical-binding: t; -*-

(require 'nadvice)

(defun par-tprop1-propertize-row (label &rest values)
  (prin1 (cons label values))
  (terpri))

(let* ((source (copy-sequence "abcdefghij"))
       (copy (propertize source 'tag 'first 'face 'bold 'tag 'last)))
  (par-tprop1-propertize-row 'plain (text-properties-at 0 copy)
                           (text-properties-at 9 copy)
                           (text-properties-at 0 source)
                           (eq source copy)))

(let* ((value (list 'shared))
       (source (copy-sequence "abcdef")))
  (add-text-properties 0 2 (list 'tag 'left 'payload value) source)
  (add-text-properties 4 6 '(tag right) source)
  (let ((copy (propertize source 'tag 'new 'face 'bold)))
    (par-tprop1-propertize-row 'intervals
                             (text-properties-at 0 copy)
                             (text-properties-at 2 copy)
                             (text-properties-at 4 copy)
                             (eq (get-text-property 1 'payload copy) value)
                             (eq (text-properties-at 0 source)
                                 (text-properties-at 0 copy)))
    (put-text-property 1 2 'tag 'changed copy)
    (aset copy 0 ?z)
    (par-tprop1-propertize-row 'ownership source
                             (get-text-property 1 'tag source)
                             (get-text-property 1 'tag copy)
                             (get-text-property 0 'tag copy))))

(let* ((mixed (propertize "éλ🙂" 'face 'bold))
       (bytes (propertize (unibyte-string 240 65) 'face 'bold)))
  (par-tprop1-propertize-row 'encoding
                           (string-to-list mixed) (multibyte-string-p mixed)
                           (string-to-list bytes) (multibyte-string-p bytes)
                           (get-text-property 2 'face mixed)
                           (get-text-property 1 'face bytes)))

(let* ((source (propertize "abc" 'tag 5))
       (same (propertize source))
       (empty (propertize "" 'face 'bold)))
  (par-tprop1-propertize-row 'empty-and-no-arguments
                           (length empty) (text-properties-at 0 empty)
                           (eq same source) (text-properties-at 0 same)))

(let ((properties nil))
  (dotimes (i 33)
    (setq properties (cons (intern (format "tprop-key-%d" i)) (cons i properties))))
  (let ((string (apply #'propertize "word" properties)))
    (par-tprop1-propertize-row 'wide-plist
                             (length (text-properties-at 0 string))
                             (get-text-property 3 'tprop-key-32 string))))

(dolist (args '((42 face bold) ("abc" face)))
  (condition-case err
      (apply #'propertize args)
    (error (apply #'par-tprop1-propertize-row 'error err))))

(let* ((fn (byte-compile '(lambda (s) (propertize s 'face 'bold))))
       (around (lambda (next &rest args) (cons 'advised (apply next args)))))
  (unwind-protect
      (progn
        (advice-add 'propertize :around around)
        (let ((value (funcall fn "abc")))
          (par-tprop1-propertize-row 'dispatch (car value)
                                   (text-properties-at 0 (cdr value)))))
    (advice-remove 'propertize around)))

(when (and (fboundp 'nelisp--tp-propertize)
           (subrp (symbol-function 'nelisp--tp-propertize)))
  (let* ((identity (make-hash-table :test 'eq))
         (content (make-hash-table :test 'equal))
         (plain (copy-sequence "abc"))
         (sidecar (copy-sequence "abc"))
         (mismatch (copy-sequence "abc"))
         (wide nil))
    (gethash plain identity)
    (gethash plain content)
    (nelisp--string-mark-intervals sidecar 'sidecar)
    (nelisp--string-mark-intervals mismatch t)
    (puthash mismatch (vector nil nil 2 nil 2 1) identity)
    (dotimes (i 33)
      (setq wide (cons i (cons t wide))))
    (unless (stringp (nelisp--tp-propertize plain identity '(face bold)))
      (error "Native propertize is unavailable for an ordinary string"))
    (dolist (case (list (list 'sidecar sidecar identity '(face bold))
                        (list 'wrong-table plain content '(face bold))
                        (list 'non-string 3 identity '(face bold))
                        (list 'empty "" identity '(face bold))
                        (list 'no-properties plain identity nil)
                        (list 'odd-plist plain identity '(face))
                        (list 'wide-plist plain identity wide)
                        (list 'outdated-tree mismatch identity '(face bold))))
      (when (apply #'nelisp--tp-propertize (cdr case))
        (error "Native propertize accepted %s" (car case))))))

(princ "par-tprop1-propertize done\n")
