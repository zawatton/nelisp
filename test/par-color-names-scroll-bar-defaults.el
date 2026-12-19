;;; par-color-names-scroll-bar-defaults.el --- Color names without a display -*- lexical-binding: t; -*-

;; A frame without a display approximates names by its terminal palette, so
;; "green" and "gray" differ here from their X values.
(dolist (name '("black" "red" "green" "yellow" "blue" "magenta" "cyan" "white"
                "gray" "grey" "brightblack" "brightred" "brightgreen"
                "brightyellow" "brightblue" "brightmagenta" "brightcyan"
                "brightwhite" "Red" "YELLOW" "Gray" "dark red" "orange"))
  (prin1 (list name (color-values name)))
  (terpri))

;; Both are buffer-local C variables whose default is t.
(dolist (variable '(horizontal-scroll-bar vertical-scroll-bar))
  (prin1 (list variable (default-value variable) (symbol-value variable)
               (special-variable-p variable)
               (local-variable-if-set-p variable)
               (with-temp-buffer (set variable nil)
                                 (list (symbol-value variable)
                                       (default-value variable)))))
  (terpri))
