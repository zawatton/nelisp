;;; ir-tramp-rows.el --- Tramp Ir fixtures  -*- lexical-binding: t; -*-

;; Load after ir-rows.el and only for trl, apr and rhk.  Interning the
;; Tramp fixture symbols would otherwise perturb other Ir rows.

(defvar selfgate-sink)

(defvar tramp-persistency-file-name)

(defun selfgate-trl (n)
  "Reload byte-compiled Tramp N times after requiring it."
  (let ((tramp-persistency-file-name nil))
    (require 'tramp)
    (unless (string-suffix-p ".elc" (locate-library "tramp"))
      (error "Expected byte-compiled Tramp"))
    (let ((step (byte-compile (lambda () (load "tramp" nil t)))))
      (dotimes (_ n) (setq selfgate-sink (funcall step)))))
  (when (> n 0)
    (unless (eq selfgate-sink t) (error "Tramp did not load"))))

(defun selfgate-apr (n)
  "Find Tramp compatibility functions N times after requiring Tramp."
  (let ((tramp-persistency-file-name nil))
    (require 'tramp))
  (let ((step (byte-compile
               (lambda () (apropos-internal "\\`tramp-compat-" #'functionp)))))
    (dotimes (_ n) (setq selfgate-sink (funcall step))))
  (when (> n 0)
    (unless (memq 'tramp-compat-take selfgate-sink)
      (error "Expected a Tramp compatibility function"))))

(defvar selfgate-hook nil)

(defun selfgate-rhk (n)
  "Run a hook with 30 property-setting lambdas N times."
  (let ((selfgate-hook
         (mapcar (lambda (i)
                   (byte-compile
                    (lambda () (put 'selfgate-hook 'selfgate-result i))))
                 (number-sequence 1 30)))
        (step (byte-compile (lambda () (run-hooks 'selfgate-hook)))))
    (dotimes (_ n) (setq selfgate-sink (funcall step))))
  (when (> n 0)
    (unless (and (null selfgate-sink) (equal (get 'selfgate-hook 'selfgate-result) 30))
      (error "Unexpected hook result"))))
