;;; par-intl2-norm.el --- normalisation -*- lexical-binding: t; -*-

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

;; Normalisation.
(defvar par-intl2-forms
  (list #'ucs-normalize-NFD-string #'ucs-normalize-NFC-string
        #'ucs-normalize-NFKD-string #'ucs-normalize-NFKC-string
        #'ucs-normalize-HFS-NFD-string #'ucs-normalize-HFS-NFC-string))

(par-intl2-blocks 'norm #x2000 #x30000
;; Every character with a decomposition or a combining class, and a sample
  ;; of the others (all of them take minutes).
  (when (and (not (and (>= c #xd800) (< c #xe000)))
             (or (= (% c 97) 0)
                 (and (not (and (>= c #xac00) (< c #xd7a4)))
                      (or (not (equal (get-char-code-property c 'decomposition) (list c)))
                          (> (get-char-code-property c 'canonical-combining-class) 0)))))
    (mapcar (lambda (f) (funcall f (string c))) par-intl2-forms)))

(dolist (s (list "" "abc" (string ?e #x301 ?a #x30a ?q #x323 #x307 ?q #x307 #x323)
                 (string #x1100 #x1161 #x11a8 #xac00 #x11a8) (string #x212b #x2126 #x1e9b #x323)
                 (string #xfb01 #x2163 #xff76 #xff9e #x30ab #x3099) "ひ゛ら" (string #x05d0 #x05b4)
                 (string #x0915 #x093c #x0958) (string #xf900 #x2f800) (string #x340 #x341 #x374)))
  (princ (format "%S %S\n" (string-to-list s)
                 (mapcar (lambda (f) (string-to-list (funcall f s))) par-intl2-forms)))
  (with-temp-buffer
    (dolist (f '(ucs-normalize-NFD-region ucs-normalize-NFC-region
                 ucs-normalize-NFKD-region ucs-normalize-NFKC-region))
      (erase-buffer)
      (insert "[" s "]")
      (funcall f (point-min) (point-max))
      (princ (format "%S %d " (string-to-list (buffer-string)) (point))))
    (terpri)))

;;; par-intl2-norm.el ends here
