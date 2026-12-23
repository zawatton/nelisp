;;; type1-census-driver.el --- Checked typing census entry points -*- lexical-binding: t; -*-

(declare-function type1-direct "type1-probe" (command))
(declare-function type1-sample "type1-probe" (mode entry command count &optional untimed))

(defun type1-census-self-insert (_command)
  (self-insert-command 1))

(defun type1-census-newline (_command)
  (newline 1))

(defun type1-census-delete (_command)
  (with-suppressed-warnings ((interactive-only delete-backward-char))
    (delete-backward-char 1)))

(defun type1-census-entry (entry command)
  (if (eq entry 'direct)
      (pcase command
        ('self-insert-command #'type1-census-self-insert)
        ('newline #'type1-census-newline)
        ('delete-backward-char #'type1-census-delete)
        (_ #'type1-direct))
    entry))

(defun type1-census-run ()
  (setq gc-cons-threshold most-positive-fixnum)
  (let* ((mode (intern (getenv "TYPE1_MODE")))
         (entry (intern (getenv "TYPE1_ENTRY")))
         (command (intern (getenv "TYPE1_COMMAND")))
         (count (string-to-number (getenv "TYPE1_N")))
         (gc-cons-threshold most-positive-fixnum))
    (type1-sample mode (type1-census-entry entry command) command count t)
    (princ "TYPE1-CENSUS-COMPLETE\n")))
