;;; -*- lexical-binding: t; -*-

(let ((face (make-face 'par-face-font-style))
      (frame (selected-frame)))
  (dolist (entry (list (cons :weight 'bold)
                       (cons :weight (make-symbol "BoLD"))
                       (cons :slant 'ITALIC)
                       (cons :width (make-symbol "Condensed"))
                       (cons :weight (make-symbol (concat "bold" (string 0) "suffix")))
                       (cons :weight (make-symbol "blacK"))))
    (let ((attribute (car entry))
          (value (cdr entry)))
      (prin1
       (list attribute
             (condition-case err
                 (progn
                   (set-face-attribute face frame attribute value)
                   (eq (face-attribute face attribute frame) value))
               (error (car err)))))
      (terpri))))
