;;; ir-tramp-rows.el --- Tramp Ir fixtures  -*- lexical-binding: t; -*-

;; Loaded by the Tramp row functions in ir-rows.el.

(defvar selfgate-sink)

(defvar tramp-persistency-file-name)

(defun selfgate-tramp-reload (n)
  "Reload byte-compiled Tramp N times after requiring it."
  (let* ((tramp-persistency-file-name nil)
         (directory (getenv "SELFGATE_TRAMP_ELC_DIR"))
         (load-path (if directory (cons directory load-path) load-path)))
    (require 'tramp)
    (unless (string-suffix-p ".elc" (locate-library "tramp"))
      (error "Expected byte-compiled Tramp"))
    (let ((step (byte-compile (lambda () (load "tramp" nil t)))))
      (dotimes (_ n) (setq selfgate-sink (funcall step)))))
  (when (> n 0)
    (unless (eq selfgate-sink t) (error "Tramp did not load"))))

(defvar selfgate-hook nil)

(defun selfgate-tramp-run-hooks (n)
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
