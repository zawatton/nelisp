;;; par-custom-declarations.el --- Custom declaration contracts -*- lexical-binding: t; -*-

(require 'custom)
(require 'cus-face)
(require 'cl-lib)

(defvar par-custom-file
  (expand-file-name "fixtures/custom-declarations.el"
                    (file-name-directory load-file-name)))
(load par-custom-file nil t t t)

(defun par-custom-row (name result)
  (princ (format "%s %S\n" name result)))

;; Negative controls perturb one observable at a time.
(pcase (getenv "PAR_CUSTOM_MUTATION")
  ("value" (setq par-custom-existing 3))
  ("group" (put 'par-custom 'custom-group nil))
  ("order" (put 'par-custom-second 'custom-dependencies nil))
  ("face" (put 'par-custom-face 'face-defface-spec '((t :underline t)))))

(par-custom-row 'metadata
                (list (get 'par-custom-existing 'standard-value)
                      (get 'par-custom-existing 'custom-type)
                      (get 'par-custom 'custom-group)
                      (get 'par-custom 'group-documentation)))
(let ((group (make-symbol "par-custom-members")))
  (custom-add-to-group group 'option 'custom-variable)
  (custom-add-to-group group 'option 'custom-face)
  (custom-add-to-group group 'option 'custom-variable)
  (custom-add-to-group group "option" 'custom-variable)
  (custom-add-to-group group (copy-sequence "option") 'custom-variable)
  (par-custom-row 'group-members (get group 'custom-group)))
(par-custom-row 'custom-variable
                (mapcar (lambda (s) (and (custom-variable-p s) t))
                        '(par-custom-existing par-custom-ordinary par-custom-face)))
(par-custom-row 'initialize
                (list par-custom-existing par-custom-prebound par-custom-first par-custom-second
                      par-custom-default par-custom-changed
                      (reverse par-custom-events)))
(par-custom-row
 'delayed
 (let ((custom-delayed-init-variables nil)
       (option (make-symbol "par-custom-delayed")))
   (custom-declare-variable option 23 "Delayed setting."
                            :type 'integer :initialize #'custom-initialize-delay)
   (when (equal (getenv "PAR_CUSTOM_MUTATION") "delayed")
     (setq custom-delayed-init-variables nil))
   (let ((pending (list (boundp option)
                        (eq (car custom-delayed-init-variables) option)
                        (get option 'standard-value))))
     (let ((custom-delayed-init-variables t))
       (custom-initialize-delay option 23))
     (list pending (default-value option)))))
(setq par-custom-events nil)
(custom-set-variables '(par-custom-second 12) '(par-custom-first 11))
(par-custom-row 'set-after (reverse par-custom-events))

;; Exercise actual face-spec selection with a controlled window-system
;; response so the same probe can run in the headless parity gate.
(let ((spec (face-default-spec 'par-custom-face)))
  (par-custom-row 'face-spec
                  (list spec (get 'par-custom-face 'face-defface-spec)))
  (par-custom-row 'tty (face-spec-choose spec (selected-frame)))
  (cl-letf (((symbol-function 'window-system) (lambda (&optional _frame) 'x)))
    (par-custom-row 'graphic (face-spec-choose spec (selected-frame)))))

(par-custom-row 'load-history
                (mapcar (lambda (item)
                          (and (member item (cdr (assoc par-custom-file load-history))) t))
                        '(par-custom-existing par-custom-second
                          (defface . par-custom-face))))
