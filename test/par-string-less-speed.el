;;; par-string-less-speed.el --- string< comparison shapes and errors -*- lexical-binding: t; -*-

(defun par-string-less-speed-report (label a b)
  (prin1 (list label (condition-case err (string< a b) (error err))))
  (terpri))

(par-string-less-speed-report 'short-less "a" "b")
(par-string-less-speed-report 'short-equal "same" "same")
(par-string-less-speed-report 'short-greater "z" "a")
(par-string-less-speed-report 'long-less (make-string 128 ?a)
                               (concat (make-string 127 ?a) "b"))
(par-string-less-speed-report 'long-equal (make-string 128 ?a)
                               (make-string 128 ?a))
(par-string-less-speed-report 'multibyte-less "日本" "日本語")
(par-string-less-speed-report 'multibyte-greater "語" "日")
(par-string-less-speed-report 'empty "" "a")
(par-string-less-speed-report 'mixed-encoding (unibyte-string 233) "é")
(par-string-less-speed-report 'wrong-first 1 "x")
(par-string-less-speed-report 'wrong-second "x" 1)
