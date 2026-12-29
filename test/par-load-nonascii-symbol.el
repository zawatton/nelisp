;;; par-load-nonascii-symbol.el --- names of symbols read from a file -*- lexical-binding: t -*-

;;; Code:

(let ((file (make-temp-file "par-load" nil ".el"))
      (coding-system-for-write 'utf-8-unix))
  (write-region
   ";;; -*- lexical-binding: t -*-\n(defvar par-load-names (list 'Åäö 'γ-bar 'plain \"é\" ?é))\n"
   nil file nil 'silent)
  (load file nil t t)
  (delete-file file))
(dolist (object (symbol-value 'par-load-names))
  (prin1 (if (symbolp object)
             (let ((name (symbol-name object)))
               (list object (length name) ;; NeLisp makes an ASCII name of such a file multibyte.
                     (and (string-match-p "[^[:ascii:]]" name)
                          (multibyte-string-p name))
                     (eq object (intern-soft name))
                     (downcase name)))
           object))
  (terpri))

;;; par-load-nonascii-symbol.el ends here
