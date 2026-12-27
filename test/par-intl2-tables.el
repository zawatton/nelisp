;;; par-intl2-tables.el --- character tables -*- lexical-binding: t; -*-

(require 'ucs-normalize)

;; GNU startup leaves these so; a runtime started from the dump does not.
(setq redisplay--inhibit-bidi nil)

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

(par-intl2-blocks 'script #x4000 #x40000 (aref char-script-table c))
(par-intl2-blocks 'cats #x4000 #x40000 (category-set-mnemonics (char-category-set c)))
(par-intl2-blocks 'syntax #x4000 #x40000 (char-syntax c))
(par-intl2-blocks 'printable #x4000 #x30000 (aref printable-chars c))
(par-intl2-blocks 'resolved #x4000 #x30000 (char-resolve-modifiers c))
(par-intl2-blocks 'composition #x4000 #x20000
  (let ((r (aref composition-function-table c)))
    (mapcar (lambda (rule)
              (list (aref rule 0) (aref rule 1) (aref rule 2)))
            r)))

;;; par-intl2-tables.el ends here
