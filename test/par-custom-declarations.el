;;; -*- lexical-binding: t; -*-

(defgroup par-custom-declarations nil "Custom declaration parity.")
(custom-declare-variable 'par-custom-options '(quote (1 "two")) "A compound option."
  :type '(list integer string)
  :group 'par-custom-declarations)
(put 'par-custom-saved 'saved-value '((quote (3 "four"))))
(custom-declare-variable 'par-custom-saved '(quote (1 "two")) "An option with a saved value."
  :type '(list integer string)
  :group 'par-custom-declarations)

(defface par-custom-face '((t :weight bold)) "A test face."
  :group 'par-custom-declarations)
(defface par-custom-face '((t :slant italic)) "A repeated declaration."
  :group 'par-custom-declarations)

(dolist (symbol '(par-custom-options par-custom-saved))
  (prin1 (list (get symbol 'standard-value)
               (get symbol 'custom-type)
               (get symbol 'saved-value)
               (symbol-value symbol)))
  (terpri))
(prin1 (get 'par-custom-face 'face-defface-spec))
(terpri)
