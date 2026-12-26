;; -*- lexical-binding: t; -*-
(setq backtrace-on-error-noninteractive nil load-prefer-newer t)
(require 'nelisp-standalone-build)
(let ((nelisp-standalone--target 'macos-aarch64))
 (let ((s (nelisp-standalone--darwin-libsystem-units)))
  (dolist (u s) (dolist (x (plist-get u :sections)) (princ (format "%s %s\n" (plist-get u :name) (if (stringp (cdr x)) (length (cdr x)) (cdr x)))))))
 (nelisp-standalone--compile-to-unit "os.o" (cons 'seq (nelisp-standalone--reader-os-source-forms)))
 (dolist (f (list (nelisp-standalone--float-time-unit) (nelisp-standalone--target-start-unit t))) (princ (plist-get f :relocs))))
