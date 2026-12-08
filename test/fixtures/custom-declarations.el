;;; custom-declarations.el --- Public declaration fixture -*- lexical-binding: t; -*-

(defvar par-custom-events nil)
(defun par-custom-set (symbol value)
  (push (list symbol value) par-custom-events)
  (set-default symbol value))
(defun par-custom-init (symbol expression)
  (push (list 'initialize symbol (eval expression t)) par-custom-events)
  (custom-initialize-set symbol expression))

(defgroup par-custom nil "Declaration group." :group 'emacs)

(setq par-custom-existing 17)
(custom-declare-variable 'par-custom-existing 3 "Existing setting." :type 'integer :group 'par-custom)
(setq par-custom-prebound 19)
(defcustom par-custom-prebound 4 "Prebound setting." :group 'par-custom)
(defcustom par-custom-first 5 "First setting." :type 'integer :group 'par-custom
  :set #'par-custom-set)
(defcustom par-custom-second 7 "Second setting." :type 'integer :group 'par-custom
  :initialize #'par-custom-init :set #'par-custom-set :set-after '(par-custom-first))
(defcustom par-custom-default 8 "Default setting." :type 'integer :group 'par-custom
  :initialize #'custom-initialize-default :set #'par-custom-set)
(defcustom par-custom-changed 9 "Changed setting." :type 'integer :group 'par-custom
  :initialize #'custom-initialize-changed :set #'par-custom-set)
(defvar par-custom-ordinary 1)

(defface par-custom-face
  '((((type tty)) :weight bold)
    (((type graphic)) :slant italic)
    (t :underline t))
  "Declaration face." :group 'par-custom)

(when (equal (getenv "PAR_CUSTOM_MUTATION") "history")
  (setq current-load-list (delq 'par-custom-existing current-load-list)))
