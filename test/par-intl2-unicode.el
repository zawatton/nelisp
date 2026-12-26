;;; par-intl2-unicode.el --- bidi, composition and describe-char -*- lexical-binding: t; -*-

(require 'ucs-normalize)

;; GNU startup leaves these so; a runtime started from the dump does not.
(setq redisplay--inhibit-bidi nil)
(setq-default buffer-file-coding-system (quote utf-8-unix))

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
