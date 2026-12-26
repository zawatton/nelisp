;;; par-intl2-unicode.el --- normalisation, categories, scripts, bidi, composition -*- lexical-binding: t; -*-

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

;; Normalisation.
(defvar par-intl2-forms
  (list #'ucs-normalize-NFD-string #'ucs-normalize-NFC-string
        #'ucs-normalize-NFKD-string #'ucs-normalize-NFKC-string
        #'ucs-normalize-HFS-NFD-string #'ucs-normalize-HFS-NFC-string))

(par-intl2-blocks 'norm #x2000 #x30000
  (unless (and (>= c #xd800) (< c #xe000))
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

;; Bidi helpers.
(dolist (s (list "abc" "אבג" "abc אבג def" "١٢٣ abc" "(א) [ب]" "a\u200fb\u202ec\u202c"
                 "" "123" "\n\nאב" "‏x"))
  (princ (format "%S %S\n" s
                 (mapcar (lambda (f) (par-intl2-try f))
                         (list (lambda () (bidi-string-mark-left-to-right s))
                               (lambda () (bidi-find-overridden-directionality 0 (length s) s))
                               (lambda () (with-temp-buffer (insert s)
                                            (list (current-bidi-paragraph-direction)
                                                  (bidi-find-overridden-directionality
                                                   (point-min) (point-max)))))
                               (lambda () (buffer-substring-with-bidi-context 1 1))
                               (lambda () (with-temp-buffer (insert s)
                                            (buffer-substring-with-bidi-context
                                             (point-min) (point-max))))
                               (lambda () (bidi-resolved-levels))))))

;; Composition.
(dolist (s (list "abc" (string ?e #x301) "हिन्दी" "ไม้" "👨‍👩‍👧"))
  (princ (format "%S %S\n" s
                 (mapcar (lambda (f) (par-intl2-try f))
                         (list (lambda () (compose-string (copy-sequence s)))
                               (lambda () (decompose-string (compose-string (copy-sequence s))))
                               (lambda () (with-temp-buffer
                                            (insert s)
                                            (compose-region (point-min) (point-max))
                                            (list (find-composition (point-min) nil nil t)
                                                  (progn (decompose-region (point-min) (point-max))
                                                         (find-composition (point-min))))))
                               (lambda () (let ((c (compose-chars ?a ?b))) (list c (get-text-property 0 'composition c))))
                               (lambda () (string-width (compose-string (copy-sequence s) 0 nil ?X)))))))))

;; describe-char.
(dolist (c (list ?a ?é ?λ ?中 ?あ ?א #x301 ?\t ?\n #x80 #x3fff80 #x1f600 #xe000 ?\s #x200b #xa0))
  (with-temp-buffer
    (insert c)
    (goto-char 1)
    (let ((out (par-intl2-try
                (lambda ()
                  (describe-char 1)
                  (with-current-buffer "*Help*" (buffer-string))))))
      (princ (format "describe %x\n%s\n" c out)))))

;;; par-intl2-unicode.el ends here
