;;; par-term-xterm.el --- term/xterm is GNU's file  -*- lexical-binding: t; -*-
(defun par-term-xterm--row (name value)
  (princ (format "%s %S\n" name value)))

(dolist (library '(term/screen term/st term/tmux term/rxvt term/konsole))
  (par-term-xterm--row library (condition-case err (require library) (error err))))
(par-term-xterm--row 'features (list (featurep 'term/xterm) (featurep 'xterm)))
(par-term-xterm--row 'bound
                     (list (fboundp 'terminal-init-xterm)
                           (fboundp 'xterm--query)
                           (boundp 'xterm--extra-capabilities-type)
                           (boundp 'xterm-max-cut-length)))
(dolist (key '("\e[1;5A" "\e[24;2~" "\e[I" "\e[200~"))
  (par-term-xterm--row (prin1-to-string key) (lookup-key xterm-function-map key)))
(par-term-xterm--row 'paste (interactive-form 'xterm-paste))
(par-term-xterm--row 'paste-arity (func-arity (indirect-function 'xterm-paste)))
