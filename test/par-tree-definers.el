;;; par-tree-definers.el -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

(defvar par-definers-inits 0)
(set 'par-definers-bound 12)
(prin1
 (list (eval '(defvar par-definers-bound (setq par-definers-inits (1+ par-definers-inits))
               "Keep the bound value.") t)
       (symbol-value 'par-definers-bound)
       (special-variable-p 'par-definers-bound)
       (get 'par-definers-bound 'variable-documentation)
       par-definers-inits))
(terpri)

(prin1
 (list (eval '(defvar par-definers-void (setq par-definers-inits
                                              (1+ par-definers-inits))) t)
       (default-value 'par-definers-void)
       (special-variable-p 'par-definers-void)
       par-definers-inits))
(terpri)

(make-variable-buffer-local 'par-definers-local)
(set-default 'par-definers-local 'default)
(with-temp-buffer
  (setq-local par-definers-local 'local)
  (prin1
   (list (eval '(defvar par-definers-local
                  (setq par-definers-inits (1+ par-definers-inits))) t)
         (symbol-value 'par-definers-local)
         (default-value 'par-definers-local)
         par-definers-inits)))
(terpri)

(defvar par-definers-special)
(makunbound 'par-definers-special)
(prin1
 (list (eval '(let ((par-definers-special 'temporary))
                (defvar par-definers-special 'outer)
                par-definers-special)
             t)
       (default-value 'par-definers-special)))
(terpri)

(prin1
 (list (eval '(defconst par-definers-constant
                 (list (setq par-definers-inits (1+ par-definers-inits)))
               "First constant doc.") t)
       (symbol-value 'par-definers-constant)
       (eval '(defconst par-definers-constant
                 (list (setq par-definers-inits (1+ par-definers-inits)))
               "Updated constant doc.") t)
       (symbol-value 'par-definers-constant)
       (get 'par-definers-constant 'variable-documentation)
       (get 'par-definers-constant 'risky-local-variable)))
(terpri)

(prin1
 (eval '(let ((par-definers-lexical 'lexical))
          (defvar par-definers-lexical)
          (list par-definers-lexical (special-variable-p 'par-definers-lexical)))
       t))
(terpri)
