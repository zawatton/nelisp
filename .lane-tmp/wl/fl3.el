(load (expand-file-name ".lane-tmp/wl/common3.el") nil t)
(dolist (d (directory-files (expand-file-name "vendor/emacs-lisp") t "^[^.]")) (when (file-directory-p d) (add-to-list (quote load-path) d))) (add-to-list (quote load-path) (expand-file-name "vendor/emacs-lisp"))
(require 'font-lock) (require 'org)
(setq wl-base (wl-snap) wl-tab-base (wl-tabsnap))
(with-temp-buffer
  (dotimes (i 200)
    (insert (format ";; comment %d\n(defun fl-fn%d (a b &optional c) \"Docstring %d with `quoted'.\"\n  (let ((x (if c (+ a b) 'sym)) (s \"string literal\"))\n    (cond ((eq a 1) (message \"%%s\" x)) (t (setq b :keyword)))\n    (when (stringp s) (concat s \"x\") ?a)))\n" i i i)))
  (emacs-lisp-mode) (font-lock-mode 1) (font-lock-ensure))
(with-temp-buffer
  (dotimes (i 60) (insert (format "* TODO Heading %d :t:\nText *bold* /it/ [[http://x][l]] =c= ~v~\n#+begin_src emacs-lisp\n(+ 1 %d)\n#+end_src\n| a | b |\n" i i)))
  (org-mode) (font-lock-mode 1) (font-lock-ensure))
(wl-report "fontlock")
