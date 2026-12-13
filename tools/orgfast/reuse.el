;;; reuse.el --- Prototype, not for merge. Single immutable study context -*- lexical-binding: t; -*-
;; For the driver only.  The caller guarantees fixed Org settings, function
;; definitions, syntax tables and buffer environment. Never publish the seed.
(require 'org-element)
(defun study-reparent (tree)
  ;; Org 31.1 copies secondary parents but clears ordinary child parents.
  (dolist (child (cddr tree))
    (org-element-put-property child :parent tree)
    (when (consp child) (study-reparent child)))
  tree)
(defvar study-key nil)
(defvar study-private nil)
(defvar study-hits 0)
(defun study-current-key ()
  (list (current-buffer) (buffer-modified-tick) (point-min) (point-max)))
(defun study-seed (tree)
  (setq study-key (study-current-key)
        study-private tree))
(defun study-reuse ()
  (if (equal study-key (study-current-key))
      (setq study-hits (1+ study-hits))
    (study-seed (org-element-parse-buffer)))
  (study-reparent (org-element-copy study-private t)))
(defun study-finish () (princ (format "cache hits %d\n" study-hits)))
