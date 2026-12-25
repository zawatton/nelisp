;;; par-fx-init-warm.el --- Init profile FX records -*- lexical-binding: t; -*-

(require 'cl-seq)
(require 'easymenu)
(require 'rx)

(when (and (fboundp 'nemacs-runtime-dump-reinit)
           (boundp 'nelisp--fx-table))
  (dolist (name '(cl-position easy-menu-name-match rx--to-expr
                  emacs-cc-coding-3--japanese-spec emacs-cc-coding-4--attrs
                  emacs-cc-coding-4--attr window-parameter))
    (let ((fn (nelisp--closure-cons (symbol-function name))))
      (unless (and (eq (car-safe fn) 'closure)
                   (vectorp (gethash (nthcdr 3 fn) nelisp--fx-table)))
        (error "Missing baked init FX record for %S" name)))))

(defun par-fx-init-menu-match ()
  (easy-menu-name-match 'item '(item . "Item")))

(prin1 (list (cl-position 'b '(a b c))
             (par-fx-init-menu-match)
             (rx--to-expr '(or "a" "b"))))
(terpri)

(let ((original (symbol-function 'easy-menu-name-match)))
  (unwind-protect
      (progn
        (fset 'easy-menu-name-match (lambda (_name _item) 'replacement))
        (prin1 (list (par-fx-init-menu-match) (par-fx-init-menu-match)))
        (terpri))
    (fset 'easy-menu-name-match original)))
(prin1 (list (par-fx-init-menu-match)))
(terpri)

(defun par-fx-init-adjust (number)
  (1+ number))

(let ((original (symbol-function 'par-fx-init-adjust))
      (replacement (eval '(lambda (number) (1- number)) t)))
  (dotimes (i 80)
    (unless (and (= (par-fx-init-adjust i) (1+ i))
                 (= (funcall replacement i) (1- i)))
      (error "Unexpected result while warming the two closure bodies")))
  (unwind-protect
      (progn
        (fset 'par-fx-init-adjust replacement)
        (prin1 (list 'warm-closure-rebind
                     (funcall original 80) (par-fx-init-adjust 80)))
        (terpri))
    (fset 'par-fx-init-adjust original)))
