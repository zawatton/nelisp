;;; standalone-rplaca-alias-check.el --- rplaca and rplacd without libraries -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;; Load nothing first: the names must come from the core, and the genuine
;; `advice.el' and its `defadvice' must work with them.
(let ((cell (list 1 2)))
  (unless (eq (symbol-function 'rplaca) 'setcar) (error "rplaca is not an alias of setcar"))
  (unless (eq (symbol-function 'rplacd) 'setcdr) (error "rplacd is not an alias of setcdr"))
  (unless (eq (rplaca cell 'a) 'a) (error "rplaca result"))
  (unless (equal (rplacd cell '(b)) '(b)) (error "rplacd result"))
  (unless (equal cell '(a b)) (error "cell after the changes")))
(defun rplaca-alias-check--target (x) (* x 2))
(require 'advice)
(eval '(defadvice rplaca-alias-check--target (around twice activate)
         ad-do-it
         (setq ad-return-value (1+ ad-return-value)))
      t)
(unless (= (rplaca-alias-check--target 5) 11) (error "advice is not active"))
(ad-disable-advice 'rplaca-alias-check--target 'around 'twice)
(ad-activate 'rplaca-alias-check--target)
(unless (= (rplaca-alias-check--target 5) 10) (error "advice is not disabled"))
(princ "standalone-rplaca-alias-check: PASS\n")
