;;; par-intl2-quail.el --- every Quail input method and its translations -*- lexical-binding: t; -*-

(require 'quail)
;; GNU startup loads it; a runtime started from the dump has not.
(unless input-method-alist (load "leim-list" t t))
(unless input-method-alist (load "leim/leim-list" t t))

(defun par-intl2-hash (x) (substring (md5 (format "%S" x)) 0 10))

(defun par-intl2-value (value)
  "VALUE of a key in a translation map, as something printable."
  (cond ((null value) nil)
        ((integerp value) value)
        ((stringp value) value)
        ((vectorp value) value)
        ((consp value)
         (list (if (integerp (car value)) 'index 'code)
               (par-intl2-value (cdr value))))
        ((symbolp value) value)
        (t 'other)))

(defun par-intl2-walk (map prefix depth rows)
  "Collect (KEYS . TRANSLATION) of MAP below PREFIX."
  (let ((translation (car map))
        (alist (cdr map)))
    (when translation
      (push (cons prefix (par-intl2-value translation)) rows))
    (cond
     ((functionp alist) (push (cons prefix 'function) rows))
     ;; The Tibetan maps share submaps, so their paths have no end.
     ((and (< depth 8) (< (length rows) 6000))
      (dolist (entry (sort (copy-sequence alist)
                           (lambda (a b) (< (car a) (car b)))))
        (when (consp (cdr entry))
          (setq rows (par-intl2-walk (cdr entry)
                                     (concat prefix (string (car entry)))
                                     (1+ depth) rows))))))
    rows))

;; The methods that run a program or need a server.
(defvar par-intl2-external '("robin-packages"))

(dolist (name (sort (mapcar #'car input-method-alist) #'string<))
  (princ
   (format
    "%s %s\n" name
    (condition-case e
        (with-temp-buffer
          (activate-input-method name)
          (let* ((entry (assoc name input-method-alist))
                 (map (quail-map))
                 (rows (and map (nreverse (par-intl2-walk map "" 0 nil)))))
            (if (equal (getenv "PAR_INTL2_DUMP") name)
                (mapconcat (lambda (r) (format "%S" r)) rows "\n")
              (format "%S %S %S %d %s %S %S %S %S %S %S" (nth 1 entry) (quail-title) current-input-method
                      (length rows) (par-intl2-hash rows)
                      (quail-maximum-shortest) (quail-deterministic)
                      (quail-forget-last-selection) (quail-show-layout)
                      (quail-kbd-translate)
                      (quail-guidance)))))
      (error (format "%S" (list 'error (car e) (cadr e))))))))

(princ (format "%S\n" (list (length input-method-alist)
                            default-input-method
                            current-language-environment)))

;;; par-intl2-quail.el ends here
