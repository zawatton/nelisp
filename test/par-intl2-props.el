;;; par-intl2-props.el --- character properties -*- lexical-binding: t; -*-

(require 'ucs-normalize)

(defun par-intl2-hash (x) (substring (md5 (format "%S" x)) 0 10))
(defun par-intl2-try (f)
  (condition-case e (funcall f) (error (list 'error (car e)))))

(defmacro par-intl2-blocks (tag step limit &rest body)
  "Hash BODY's value for each character `c', in blocks of STEP below LIMIT."
  (declare (indent 3))
  `(let ((i 0))
     (while (< i ,limit)
       (let (l (j 0))
         (while (< j ,step)
           (let ((c (+ i j)))
             (push (par-intl2-try (lambda () ,@body)) l))
           (setq j (1+ j)))
         (princ (format "%s %x %s\n" ,tag i (par-intl2-hash (nreverse l)))))
       (setq i (+ i ,step)))))

;; Properties of every character.
(dolist (prop '(general-category canonical-combining-class bidi-class decomposition
                mirrored mirroring paired-bracket bracket-type name
                decimal-digit-value digit-value numeric-value iso-10646-comment
                old-name uppercase lowercase titlecase special-uppercase
                special-lowercase special-titlecase))
  (par-intl2-blocks prop #x8000 #x30000 (get-char-code-property c prop)))

;;; par-intl2-props.el ends here
