project: (vc Git)
root: "ROOT/"
name: "w"
files: (".gitignore" "a.el" "b.el" "c.c" "lib/d.el")
buffers: ("a.el")
find-regexp: ((#("  (f2-beta x))" 3 10 (face xref-match)) "a.el" 3) (#("(defun f2-beta (y)" 7 14 (face xref-match)) "b.el" 1) (#("(defun f2-ignored () (f2-beta 1))" 22 29 (face xref-match)) "ignored.el" 1) (#("(defun f2-delta () (f2-beta 2))" 20 27 (face xref-match)) "lib/d.el" 1))
matches-in-files: (1 2)
etags-gen: t
visit: "TAGS"
backend: elisp
etags-defs: (("(defun f2-beta " ("b.el" 1)))
etags-defs-c: (("int f2_c(" ("c.c" 1)))
etags-apropos: (("(defun f2-alpha " ("a.el" 2)) ("(defvar f2-var " ("a.el" 4)) ("(defun f2-beta " ("b.el" 1)) ("(defun f2-use " ("b.el" 3)))
etags-refs: 4
etags-completion: ("f2-alpha" "f2-beta" "f2-use" "f2-var" "f2_c")
tags-next: t
find-definitions: (ERR user-error ("No definitions found for: f2-var"))
pop: "c.c"
elisp-backend: elisp
elisp-defs: ((#("(defun f2-alpha)" 1 6 (face font-lock-keyword-face) 7 15 (face font-lock-function-name-face)) ("a.el" 2)))
elisp-defs-var: ((#("(defvar f2-var)" 1 7 (face font-lock-keyword-face) 8 14 (face font-lock-function-name-face)) ("a.el" 4)))
elisp-apropos: ((#("(defun f2-alpha)" 1 6 (face font-lock-keyword-face) 7 15 (face font-lock-function-name-face)) ("a.el" 2)) (#("(defun f2-beta)" 1 6 (face font-lock-keyword-face) 7 14 (face font-lock-function-name-face)) ("b.el" 1)) (#("(defun f2-use)" 1 6 (face font-lock-keyword-face) 7 13 (face font-lock-function-name-face)) ("b.el" 3)) (#("(defvar f2-var)" 1 7 (face font-lock-keyword-face) 8 14 (face font-lock-function-name-face)) ("a.el" 4)))
elisp-completion: ("f2-alpha" "f2-beta" "f2-buf" "f2-norm" "f2-proj" "f2-root" "f2-use" "f2-var" "f2-wait" "f2-write" "f2-xr")
find-func: ("b.el" 36)
find-definitions-loaded: ("a.el" 4)
