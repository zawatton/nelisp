;;; par-compare-strings-kernel.el --- compare-strings ranges and errors -*- lexical-binding: t; -*-

(defun par-compare-strings-call (&rest args)
  (condition-case error-data
      (apply 'compare-strings args)
    (error error-data)))

(let ((byte (unibyte-string 233))
      (raw-character (unibyte-char-to-multibyte 233))
      (big (ash 1 100)))
  (dolist (args (list (list "abc" nil nil "abc" nil nil)
                     (list "abc" -2 10 "xbcd" 1 -1)
                     (list "abc" nil nil "abd" nil nil)
                     (list (propertize "abc" 'face 'bold) nil nil "abc" nil nil)
                     (list "É" nil nil "é" nil nil t)
                     (list byte nil nil "é" nil nil)
                     (list byte nil nil (string raw-character) nil nil)
                     (list "abc" 5 10 "abc" nil nil)
                     (list "abc" big nil "abc" nil nil)
                     (list "abc" nil big "abc" nil nil)
                     (list "abc" 'bad nil 1 nil nil)
                     (list "abc" nil nil "abc" nil 'bad)))
    (prin1 (apply #'par-compare-strings-call args))
    (terpri)))
