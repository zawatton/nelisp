plain "plain"
empty ""
red-reset #("red" 0 3 (font-lock-face (:foreground "red3")))
green #("green" 0 5 (font-lock-face (:foreground "green3")))
bold #("bold" 0 4 (font-lock-face ansi-color-bold))
underline #("under" 0 5 (font-lock-face ansi-color-underline))
bright #("bright" 0 6 (font-lock-face (:foreground "red2")))
background #("blue-bg" 0 7 (font-lock-face (:background "blue2")))
256-color #("red256" 0 6 (font-lock-face (:foreground "#FF0000")))
true-color #("rgb" 0 3 (font-lock-face (:foreground "#0C2238")))
unknown-sgr "text"
unknown-csi "ab"
incomplete "a"
multibyte #("λ赤" 1 2 (font-lock-face (:foreground "red3")))
unibyte #("ab" 1 2 (font-lock-face (:foreground "red3")))
context-split ("" #("red" 0 3 (font-lock-face (:foreground "red3"))))
reset-all #("XY" 0 1 (font-lock-face (ansi-color-bold (:background "blue2") (:foreground "red3"))))
empty-sgr "x"
wrong-type ""
control-only ""
