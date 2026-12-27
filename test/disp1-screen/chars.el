;;; chars.el --- screen scenario -*- lexical-binding: t; -*-
(s-buffer "a\tb\tc\n" "aあい\tb漢c\n" "ctl\C-a\C-? raw\200 end\n" (make-string 100 ?x) "\n"
          (make-string 45 ?あ) "\n" "word " (make-string 90 ?y) " tail\n" "e\u0301x\n" (make-string 79 ?z) "\n" (make-string 80 ?z) "\nlast\n")
