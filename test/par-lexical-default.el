;;; par-lexical-default.el --- session value of `lexical-binding' -*- lexical-binding: t; -*-

(require 'elisp-mode)
(defvar par-lexical-default-result nil)
(defun par-lexical-default-probe ()
  "Return source text that evaluates to 2 under lexical and 1 under dynamic."
  "(setq par-lexical-default-result (let ((x 1)) (funcall (let ((x 2)) (lambda () x)))))")
(defun par-lexical-default-evaluate ()
  "Evaluate the current buffer with `eval-buffer' and `eval-region'."
  (let (buffer region)
    (eval-buffer)
    (setq buffer par-lexical-default-result)
    (setq par-lexical-default-result nil)
    (eval-region (point-min) (point-max))
    (setq region par-lexical-default-result)
    (list buffer region)))
(defun par-lexical-default-mode-tag ()
  "Return the dialect tag of the Emacs Lisp `mode-name' construct."
  (substring-no-properties
   (cadr (if (buffer-local-value 'lexical-binding (current-buffer))
             (nth 1 (nth 1 mode-name))
           (nth 2 (nth 1 mode-name))))))

(let ((dir (make-temp-file "par-lexical" t)))
  (dolist (cell '(("cookie-t" . ";;; -*- lexical-binding: t; -*-\n")
                  ("cookie-nil" . ";;; -*- lexical-binding: nil; -*-\n")
                  ("no-cookie" . ";;; none\n")))
    (let ((file (expand-file-name (concat (car cell) ".el") dir))
          (warning-inhibit-types '((files missing-lexbind-cookie))))
      (with-temp-file file
        (insert (cdr cell) (par-lexical-default-probe) "\n"
                "(setq par-lexical-default-result (list lexical-binding par-lexical-default-result))\n"))
      (load file nil t t)
      (princ (format "load %s %S\n" (car cell) par-lexical-default-result))))
  (delete-directory dir t))
(princ (format "default %S auto-local %S\n"
               (default-value 'lexical-binding)
               (local-variable-if-set-p 'lexical-binding)))
(dolist (name '("*scratch*" "*Messages*"))
  (princ (format "%s %S\n" name
                 (buffer-local-value 'lexical-binding (get-buffer-create name)))))
(with-temp-buffer
  (emacs-lisp-mode)
  (princ (format "elisp-mode %S %s\n" lexical-binding (par-lexical-default-mode-tag)))
  (insert (par-lexical-default-probe))
  (eval-last-sexp nil)
  (princ (format "eval-last-sexp %S\n" par-lexical-default-result))
  (princ (format "elisp-mode eval %S\n" (par-lexical-default-evaluate))))
(with-temp-buffer
  (insert (par-lexical-default-probe))
  (princ (format "plain %S\n" (par-lexical-default-evaluate)))
  (setq lexical-binding t)
  (princ (format "set %S %S default %S\n"
                 (local-variable-p 'lexical-binding)
                 (par-lexical-default-evaluate)
                 (default-value 'lexical-binding))))
(with-current-buffer "*scratch*"
  (lisp-interaction-mode)
  (erase-buffer)
  (insert (par-lexical-default-probe))
  (eval-last-sexp nil)
  (princ (format "scratch %S %S\n" lexical-binding par-lexical-default-result)))
