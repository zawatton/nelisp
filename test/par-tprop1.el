;;; par-tprop1.el --- Text-property walks across live interval edits -*- lexical-binding: t; -*-

(require 'nadvice)

(when (boundp 'native-comp-enable-subr-trampolines)
  (setq native-comp-enable-subr-trampolines nil))

(defun par-tprop1-row (label &rest values)
  (prin1 (cons label values))
  (terpri))

(defun par-tprop1-walk (object p lo hi)
  (list (get-text-property p 'sample object)
        (text-properties-at p object)
        (next-property-change p object hi)
        (previous-property-change p object lo)
        (next-single-property-change p 'sample object hi)
        (previous-single-property-change p 'sample object lo)
        (next-single-char-property-change p 'sample object hi)
        (previous-single-char-property-change p 'sample object lo)))

(defun par-tprop1-error-kind (form)
  (condition-case err
      (funcall form)
    (error (car err))))

;; Identical contents with distinct roots, followed by an edit that keeps the
;; string length and changes the run that was read most recently.
(let ((left (copy-sequence "abcdef"))
      (right (copy-sequence "abcdef")))
  (put-text-property 1 5 'sample 'left left)
  (put-text-property 2 4 'sample 'right right)
  (par-tprop1-row 'string-roots
                  (par-tprop1-walk left 3 0 6)
                  (par-tprop1-walk right 3 0 6))
  (put-text-property 3 4 'sample 'changed right)
  (par-tprop1-row 'string-cut
                  (par-tprop1-walk right 3 0 6)
                  (par-tprop1-walk left 3 0 6))
  (set-text-properties 2 4 nil right)
  (par-tprop1-row 'string-clear (par-tprop1-walk right 3 0 6)))

;; Equal neighbouring plists can retain a physical boundary. Equal-looking
;; values with distinct identities still delimit a property change.
(let ((object (copy-sequence "abcdef"))
      (first (list 'face))
      (other (list 'face)))
  (put-text-property 0 2 'sample first object)
  (put-text-property 2 4 'sample first object)
  (put-text-property 4 6 'sample other object)
  (par-tprop1-row 'boundaries
                  (next-property-change 0 object t)
                  (next-property-change 0 object)
                  (next-single-property-change 0 'sample object)
                  (previous-property-change 4 object)
                  (previous-single-property-change 6 'sample object)))

;; Text changes move the same intervals. Narrowing changes the accessible
;; bounds independently, and overlays matter to character-property scans.
(with-temp-buffer
  (insert "abcdef")
  (put-text-property 2 6 'sample 'wide)
  (par-tprop1-row 'before-edit (par-tprop1-walk nil 4 1 7))
  (goto-char 1)
  (insert "x")
  (par-tprop1-row 'after-edit (par-tprop1-walk nil 4 1 8))
  (save-restriction
    (narrow-to-region 4 6)
    (par-tprop1-row 'narrowed (par-tprop1-walk nil 5 4 6)))
  (let ((overlay (make-overlay 4 5)))
    (overlay-put overlay 'sample 'overlay)
    (par-tprop1-row 'overlay (par-tprop1-walk nil 4 1 8))
    (delete-overlay overlay))
  (goto-char 4)
  (string-match "\\(cd\\)" "abcdef")
  (par-tprop1-walk nil 4 1 8)
  (par-tprop1-row 'read-state (point) (match-data))
  (let ((mark (copy-marker 4))
        (broken (make-marker)))
    (par-tprop1-row 'markers
                    (next-property-change mark)
                    (previous-single-property-change mark 'sample)
                    (par-tprop1-error-kind (lambda () (next-property-change broken)))
                    (par-tprop1-error-kind (lambda () (next-property-change "4")))
                    (par-tprop1-error-kind (lambda () (text-properties-at 9))))))

(put 'par-tprop1-category 'sample 'inherited)
(with-temp-buffer
  (insert "abcdef")
  (put-text-property 2 4 'category 'par-tprop1-category)
  (put-text-property 4 6 'other 'alternate)
  (par-tprop1-row 'category (get-text-property 3 'sample) (next-single-property-change 2 'sample))
  (let ((char-property-alias-alist '((sample other))))
    (par-tprop1-row 'alias (get-text-property 4 'sample) (next-single-property-change 4 'sample)))
  (let ((default-text-properties '(sample default)))
    (par-tprop1-row 'default (get-text-property 4 'sample) (next-single-property-change 4 'sample))))

(with-temp-buffer
  (insert "abcd")
  (put-text-property 1 3 'sample 'original)
  (let ((original (symbol-function 'next-property-change))
        (step (byte-compile '(lambda (pos) (next-property-change pos)))))
    (par-tprop1-row 'ordinary (funcall step 1))
    (unwind-protect
        (progn
          (fset 'next-property-change (lambda (&rest _) 'replacement))
          (par-tprop1-row 'redefined (funcall step 1)))
      (fset 'next-property-change original))
    (let ((around (lambda (fn &rest args) (list 'advised (apply fn args)))))
      (unwind-protect
          (progn
            (advice-add 'next-property-change :around around)
            (par-tprop1-row 'advised (funcall step 1)))
        (advice-remove 'next-property-change around)))))

(princ "par-tprop1 done\n")
