;;; eat-load-synthetic.el --- offline Eat Custom workload -*- lexical-binding: t; -*-

(eval-when-compile
  (defmacro eat-load-synthetic--declarations ()
    (let (forms)
      (dotimes (i 60)
        (push `(defcustom ,(intern (format "eat-load-synthetic-option-%02d" i))
                   '(("terminal" . (nil 256)))
                 "Synthetic terminal profile."
                 :type '(alist :key-type string
                               :value-type (list (choice (const nil) string)
                                                 (integer :tag "Colors")))
                 :group 'eat-load-synthetic :version "31.1")
              forms))
      (dotimes (i 10)
        (push `(defface ,(intern (format "eat-load-synthetic-face-%02d" i))
                   '((((class color) (min-colors 16)) :inherit default)
                     (t :inherit normal))
                 "Synthetic terminal face." :group 'eat-load-synthetic)
              forms))
      (cons 'progn (nreverse forms)))))

(defgroup eat-load-synthetic nil "Synthetic terminal profiles." :group 'applications)
(eat-load-synthetic--declarations)
(provide 'eat-load-synthetic)
