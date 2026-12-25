;;; par-orgexport-text-properties.el --- concat interval construction parity -*- lexical-binding: t; -*-

(defvar par-orgexport-text-properties-buffer-marker nil)

(defun par-orgexport-text-properties-dispatch (string)
  (substring (concat "<" string ">") 1 -1))

(defun par-orgexport-text-properties-caller (string)
  (funcall 'par-orgexport-text-properties-dispatch string))

(defun par-orgexport-text-properties-buffer-source ()
  (insert "abcde")
  (put-text-property 1 3 'run 'left)
  (put-text-property 3 4 'run 'middle)
  (put-text-property 4 6 'run 'right)
  (put-text-property 2 5 'extra 'shared)
  (put-text-property 1 6 'buffer-tag par-orgexport-text-properties-buffer-marker)
  (buffer-substring (point-min) (point-max)))

(defun par-orgexport-text-properties-visible (string)
  (list (substring-no-properties string)
        (mapcar (lambda (position)
                  (list (get-text-property position 'run string)
                        (get-text-property position 'extra string)
                        (get-text-property position 'buffer-tag string)))
                '(0 1 2 3 4))))

(let* ((compiled (byte-compile #'par-orgexport-text-properties-caller))
       source first second rebound negative)
  (unless (byte-code-function-p compiled)
    (error "Expected the public caller to be byte compiled"))
  (with-temp-buffer
    (setq-local par-orgexport-text-properties-buffer-marker 'buffer-one)
    (setq source (par-orgexport-text-properties-buffer-source))
    (setq first (list par-orgexport-text-properties-buffer-marker
                      (par-orgexport-text-properties-visible
                       (funcall compiled source)))))
  (with-temp-buffer
    (setq-local par-orgexport-text-properties-buffer-marker 'buffer-two)
    (let ((source-two (par-orgexport-text-properties-buffer-source)))
      (setq second (list par-orgexport-text-properties-buffer-marker
                         (par-orgexport-text-properties-visible
                          (funcall compiled source-two))))))
  (let ((old (symbol-function 'par-orgexport-text-properties-dispatch)))
    (unwind-protect
        (progn
          (fset 'par-orgexport-text-properties-dispatch
                (lambda (string) (concat "R" (substring string 0))))
          (with-temp-buffer
            (setq-local par-orgexport-text-properties-buffer-marker 'buffer-rebound)
            (let ((source-rebound (par-orgexport-text-properties-buffer-source)))
            (setq rebound
                  (list par-orgexport-text-properties-buffer-marker
                        (par-orgexport-text-properties-visible
                         (funcall compiled source-rebound))))))
          (let ((broken (copy-sequence source)))
            (set-text-properties 0 (length broken) nil broken)
            (setq negative
                  (condition-case nil
                      (progn
                        (unless (eq (get-text-property 0 'buffer-tag broken) 'buffer-one)
                          (error "wrong-visible-property"))
                        'unexpected-pass)
                    (error 'wrong-visible-property)))))
      (fset 'par-orgexport-text-properties-dispatch old)))
  (prin1 (list first second rebound negative))
  (terpri))

;;; par-orgexport-text-properties.el ends here
