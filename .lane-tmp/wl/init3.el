(load (expand-file-name ".lane-tmp/wl/common3.el") nil t)
;; synthetic init-like file: defuns, defvars, defcustoms, hooks, keymaps, macros, requires
(let ((f (expand-file-name ".lane-tmp/tmp/wl-init-gen.el")) (i 0))
  (with-temp-file f
    (insert "(require 'cl-lib)\n(require 'subr-x)\n")
    (while (< i 150)
      (insert (format "(defvar wl-v%d %d \"doc\")\n(defcustom wl-c%d '(a b c) \"doc\" :type '(repeat symbol) :group 'wl)\n" i i i))
      (insert (format "(defun wl-f%d (x &optional y) \"doc\" (let ((z (if y (+ x y) x))) (cl-loop for k from 1 to 3 collect (* k z))))\n" i))
      (insert (format "(add-hook 'wl-hook (lambda () (setq wl-v%d (1+ wl-v%d))))\n(define-key global-map (kbd \"C-c %d\") 'ignore)\n" i i (% i 10)))
      (insert (format "(setq wl-alist%d (list (cons 'a %d) (cons 'b \"s%d\")))\n(when (and (boundp 'wl-v%d) (> wl-v%d 0)) (message \"x\"))\n" i i i i i))
      (setq i (1+ i))))
  (load f nil t t))
(wl-report "init")
