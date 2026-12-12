
(emacs-lisp-mode ("(setq x 42)" "(setq y 20)" "") 2 5 ((apply 6 1 25 undo--wrap-and-run-primitive-undo 1 25 ((";; " . -13) (";; " . -1)))) 25 nil)

(python-mode ("x = 42" "y = 20" "") 3 6 ((apply 4 1 15 undo--wrap-and-run-primitive-undo 1 15 (("# " . -8) ("# " . -1)))) 15 nil)

(backward -4 1 5)

(revealed emacs-lisp-mode ("(foo)" "(list ##)" "") (3) 17)

(revealed python-mode ("x = 1" "s = \"\"\"text\"\"\"" "") (15) 22)
