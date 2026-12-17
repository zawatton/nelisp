;;; par-watch-reentrant-gc.el --- Notification lookup scratch lifetime -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

(defvar pwrg-outer 0)
(defvar pwrg-inner 0)
(defvar pwrg-events nil)
(defun pwrg-inner-watch (_symbol value operation where)
  (garbage-collect)
  (push (list 'inner value operation (null where)) pwrg-events))
(defun pwrg-outer-watch (_symbol value operation where)
  (push (list 'outer value operation (null where)) pwrg-events)
  (garbage-collect)
  (set 'pwrg-inner (+ value 10)))

(add-variable-watcher 'pwrg-outer #'pwrg-outer-watch)
(add-variable-watcher 'pwrg-inner #'pwrg-inner-watch)
(set 'pwrg-outer 1)
(let ((pwrg-outer 2)) (setq pwrg-outer 3))
(prin1 (condition-case err
           (let ((pwrg-outer 4)) (error "pending exit"))
         (error (car err))))
(terpri)
(prin1 (catch 'pwrg-exit
         (let ((pwrg-outer 5)) (throw 'pwrg-exit 'pending-throw))))
(terpri)
(remove-variable-watcher 'pwrg-outer #'pwrg-outer-watch)
(remove-variable-watcher 'pwrg-inner #'pwrg-inner-watch)
(prin1 (nreverse pwrg-events))
(terpri)
(prin1 (list pwrg-outer pwrg-inner))
(terpri)
