;;; -*- lexical-binding: t; -*-
;; `redraw-display' takes no argument and returns nil.  It once called an internal
;; function that a later file had redefined with a required argument, so every call
;; signaled wrong-number-of-arguments.  Spec = GNU 31.1 (par-redraw-display.gnu).
(defmacro row (n f)
  `(princ (format "%-30s %S\n" ,n (condition-case e ,f (error (list 'ERR (car e)))))))
(row "R1 call" (redraw-display))
(row "R2 call twice" (list (redraw-display) (redraw-display)))
(row "R3 one argument" (funcall 'redraw-display nil))
(row "R4 arity" (func-arity 'redraw-display))
(row "R5 command" (commandp 'redraw-display))
(row "R6 then redisplay" (progn (redraw-display) (redisplay t)))
(row "R7 redraw-frame" (list (redraw-frame) (redraw-frame (selected-frame))))
(row "R8 force-mode-line-update" (progn (force-mode-line-update) (force-mode-line-update t) 'ok))
