;;; par-color-values.el --- color specifications  -*- lexical-binding: t; -*-
(dolist (c '("#ff0000" "red" "#f00" "#ffff00000000" "rgb:ff/00/00" "rgbi:1.0/0.0/0.0" "#12" "nonsense" "#gg0000" "unspecified-fg" "RGB:f/0/0" "#fff00000" "#FFF" "#12345" "rgb:f/0" "rgbi:2/0/0" "rgbi:.5/.5/.5" "rgb:fffff/0/0" "#ffffffffffffffff" "#ffffffffffff"))
 (princ (format "%S %S %S %S\n" c (condition-case e (color-values c) (error (car e))) (condition-case e (color-name-to-rgb c) (error (car e))) (condition-case e (color-values-from-color-spec c) (error (car e))))))
