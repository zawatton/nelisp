;;; par-cus-start.el --- Built-in Customize variables -*- lexical-binding: t; -*-

(defun par-cus-start-print (row)
  (prin1 row)
  (terpri))

(par-cus-start-print
 (list 'negative-controls
       (boundp 'par-cus-start-never-bound)
       (require 'par-cus-start-never-provided nil t)
       (featurep 'cus-start)))

;; The GNU 31.1 X11 build supplies the defaults for these names.
(dolist (variable '(report-emacs-bug-address
                    hourglass-delay
                    tool-bar-max-label-size
                    x-bitmap-file-path
                    x-gtk-use-system-tooltips))
  (par-cus-start-print
   (list variable (boundp variable)
         (and (boundp variable) (symbol-value variable)))))

(par-cus-start-print
 (list 'require-cus-start
       (condition-case nil (require 'cus-start) (error 'error))
       (featurep 'cus-start)))

;; GNU's Linux X11 binary lacks the DOS, NS, and Haiku backends.
;; Check their defaults from the GNU 31.1 source on NeLisp, and on GNU
;; whenever its build exposes the corresponding variable.
(dolist (entry '((dos-keypad-mode #x75)
                 (dos-unsupported-char-glyph 127)
                 (ns-control-modifier control)
                 (ns-right-control-modifier left)
                 (ns-command-modifier super)
                 (ns-right-command-modifier left)
                 (ns-alternate-modifier meta)
                 (ns-right-alternate-modifier left)
                 (ns-function-modifier none)
                 (ns-antialias-text t)
                 (ns-auto-hide-menu-bar nil)
                 (ns-confirm-quit nil)
                 (ns-use-native-fullscreen t)
                 (ns-use-fullscreen-animation nil)
                 (ns-use-srgb-colorspace t)
                 (ns-scroll-event-delta-factor 1.0)
                 (ns-click-through t)
                 (haiku-use-system-tooltips t)))
  (let ((variable (car entry))
        (expected (if (and (eq (car entry) 'ns-command-modifier)
                           (featurep 'gnustep))
                      'meta
                    (cadr entry))))
    (when (or (featurep 'nelisp-elc-load) (boundp variable))
      (unless (and (boundp variable) (equal (symbol-value variable) expected))
        (error "Unexpected built-in Customize default: %S" variable)))))
