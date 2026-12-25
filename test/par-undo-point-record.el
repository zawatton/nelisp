;;; par-undo-point-record.el --- position records after an undo boundary -*- lexical-binding: t; -*-
;; GNU records point as it was at the boundary before the first edit after it.
(defvar us 5) (defun ur (n) (setq us (% (+ (* us 1103) 12345) 1048573)) (% (/ us 8) n))
(defun un-norm (l) (mapcar (lambda (e) (cond ((and (consp e) (eq (car e) t)) '(t . T)) ((and (consp e) (markerp (car e))) (list 'M (cdr e))) (t e))) l))
(dolist (hooks '(nil t)) (dolist (props '(nil t)) (dotimes (seq 6)
 (with-temp-buffer (insert "alpha beta\ngamma 漢字 delta\n") (when props (put-text-property 3 9 'face 'bold) (put-text-property 14 18 'k 1))
  (set-buffer-modified-p (= 0 (% seq 2))) (buffer-enable-undo)
  (when hooks (add-hook 'after-change-functions #'ignore nil t) (add-hook 'before-change-functions #'ignore nil t))
  (dotimes (k 25) (goto-char (1+ (ur (1+ (buffer-size)))))
   (let ((op (ur 10)))
    (condition-case e (pcase op (0 (insert "x")) (1 (insert "yy") (insert "z")) (2 (insert-and-inherit "q")) (3 (delete-char 1)) (4 (delete-char -1)) (5 (delete-region (point) (min (point-max) (+ 3 (point))))) (6 (insert-char ?w 2 t)) (7 (undo-boundary)) (8 (let ((undo-inhibit-record-point t)) (undo-boundary) (insert "i"))) (9 (let ((last-command-event ?s)) (self-insert-command 1)))) (error nil))
    (princ (format "%S %S %d %d op%d %S\n" hooks props seq k op (let ((l (un-norm buffer-undo-list))) (if (> (length l) 6) (cons (length l) (butlast l (- (length l) 6))) l))))))))))

;; Undoing puts point back where the command started.
(dolist (edit '((lambda () (goto-char 3) (insert "new")) (lambda () (goto-char 4) (delete-char 2)) (lambda () (goto-char 9) (insert "z"))))
  (with-temp-buffer
    (insert "0123456789\nabc") (buffer-enable-undo) (goto-char 9) (undo-boundary)
    (funcall edit) (undo-boundary) (goto-char 12)
    (primitive-undo 1 (cdr buffer-undo-list))
    (princ (format "undo %S %d\n" (buffer-string) (point)))))
