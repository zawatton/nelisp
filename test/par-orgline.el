;;; par-orgline.el --- Logical line motion parity -*- lexical-binding: t; -*-

(defun par-orgline-result (function &rest arguments)
  (let ((origin (point)))
    (string-match "\\(seed\\)" "seed")
    (let* ((match (match-data t))
           (result (condition-case error-data
                       (apply function arguments)
                     (error error-data))))
      (list result (- (point) origin) (equal (match-data t) match)))))

(defun par-orgline-buffer (text)
  (insert text)
  (goto-char (/ (1+ (buffer-size)) 2))
  ;; Create an interior gap without changing the fixture.
  (insert "!")
  (delete-region (1- (point)) (point)))

(defun par-orgline-check (positions offsets)
  (dolist (position positions)
    (goto-char position)
    (princ (format "%S\n"
                   (list position (par-orgline-result 'bolp)
                         (par-orgline-result 'eolp))))
    (dolist (offset offsets)
      (let (row)
        (dolist (function '(line-beginning-position line-end-position
                            pos-bol pos-eol beginning-of-line end-of-line
                            forward-line))
          (goto-char position)
          (push (par-orgline-result function offset) row))
        (princ (format "%S\n" (cons offset (nreverse row))))))))

(with-temp-buffer
  (par-orgline-buffer "αéabc\n\n0123456789\n🦊尾")
  (par-orgline-check (list 1 4 7 8 13 (point-max))
                     '(nil 1 0 2 -1 30 -30))
  (narrow-to-region 3 16)
  (par-orgline-check '(3 5 7 8 13 16) '(1 2 0 -3))
  (let ((start (copy-marker 4)) (end (copy-marker 13)))
    (dolist (range (list (list 1 20) (list 16 3) (list 7 7) (list start end)))
      (princ (format "%S\n" (apply #'par-orgline-result 'count-lines range))))))

(with-temp-buffer
  (par-orgline-buffer "abcdEFGHIjklm\nsecond\nthird")
  (put-text-property 5 10 'field 'input)
  (put-text-property 5 10 'front-sticky '(field))
  (par-orgline-check '(5 7 10 15) '(1 0 2))
  (let ((inhibit-field-text-motion t))
    (par-orgline-check '(5 7 10) '(1 2)))
  (let ((overlay (make-overlay 3 5)))
    (overlay-put overlay 'field 'output)
    (par-orgline-check '(4) '(1))
    (delete-overlay overlay))
  (put-text-property 1 5 'alternate 'output)
  (let ((char-property-alias-alist '((field alternate))))
    (par-orgline-check '(4) '(1))))

(with-temp-buffer
  (set-buffer-multibyte nil)
  (par-orgline-buffer
   (concat (unibyte-string 255) (make-string 9999 ?x) "\n" "end"))
  (par-orgline-check '(5001 10001 10002) '(nil 0 1 2))
  (dolist (function '(line-beginning-position line-end-position pos-bol pos-eol
                      end-of-line forward-line))
    (princ (format "%S\n" (par-orgline-result function 'wrong)))))

(with-temp-buffer
  (insert "abc\ndef\rg\nhij")
  (let ((selective-display t))
    (princ (format "%S\n" (par-orgline-result 'count-lines 1 (point-max)))))
  (put-text-property 5 10 'invisible t)
  (princ (format "%S\n" (par-orgline-result 'count-lines 1 (point-max) t))))

(with-temp-buffer
  (insert "hello\nworld")
  (goto-char 4)
  (let ((original (symbol-function 'pos-eol))
        (advice (lambda (value) (list 'advised value))))
    (unwind-protect
        (progn
          (advice-add 'pos-eol :filter-return advice)
          (princ (format "%S\n" (par-orgline-result 'pos-eol)))
          (advice-remove 'pos-eol advice)
          (fset 'pos-eol (lambda (&optional _) 'redefined))
          (princ (format "%S\n" (par-orgline-result 'pos-eol))))
      (fset 'pos-eol original))))
