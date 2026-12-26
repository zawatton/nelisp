;;; par-how-many-literal-fast.el --- count-matches literal fast-path rows -*- lexical-binding: t; -*-

(defun par-how-many-literal-fast--repeat (line count)
  (let* ((unit (concat line "\n"))
         (text unit)
         (n 1)
         (size (length unit)))
    (while (< n count)
      (let ((take (min n (- count n))))
        (setq text (concat text (substring text 0 (* take size)))
              n (+ n take))))
    text))

(defun par-how-many-literal-fast--run (text regexp function &optional start end fold upper)
  (with-temp-buffer
    (insert text)
    (when fold (setq case-fold-search t))
    (when upper (setq search-upper-case t))
    (goto-char (or start (point-min)))
    (let ((result (condition-case err
                      (funcall function regexp start end)
                    (error (list (car err) (cdr err))))))
      (list result (point) (match-data t) (buffer-size)
            (secure-hash 'sha256 (buffer-string))))))

(dolist (shape '(short long multibyte))
  (let* ((line (pcase shape
                 ('short "x")
                 ('long (make-string 64 ?a))
                 ('multibyte "é中")))
         (regexp line)
         (many (par-how-many-literal-fast--repeat line 10000)))
    (dolist (command '(how-many count-matches))
      (dolist (pair (list (cons 1 (concat line "\n")) (cons 10000 many)))
        (prin1 (list shape command (car pair)
                     (par-how-many-literal-fast--run
                      (cdr pair) regexp command)))
        (terpri)))))

(dolist (case '(no-match empty-regexp regexp-error range-error case-fold upper-case))
  (let* ((text (if (eq case 'empty-regexp) "a\n\nb\n" "a\nA\na\n"))
         (regexp (pcase case
                   ('no-match "z")
                   ('empty-regexp "^$")
                   ('regexp-error "[")
                   ('range-error "a")
                   ('case-fold "a")
                   ('upper-case "A")))
         (function (if (eq case 'case-fold) 'count-matches 'how-many))
         (start (if (eq case 'range-error) 0 nil))
         (end (if (eq case 'range-error) 4 nil)))
    (prin1 (list 'case case
                 (par-how-many-literal-fast--run
                  text regexp function start end
                  (memq case '(case-fold upper-case))
                  (memq case '(upper-case))))
    (terpri))))
