;;; -*- lexical-binding: t -*-
(dolist (f '("%#50.40x" "%-#50.40x" "%#.40x" "%+050.40d" "%050x" "%#050x" "%#10.5x" "% #20.8X" "%#o" "%#.10o" "%#010.3x" "%#b" "%#.0x" "%.0d" "%#08x"))
  (dolist (v (list 0 255 -255 (ash 1 100) (- (ash 1 100))))
    (princ (format "%s %s [%s]\n" f v (format f v)))))
