;;; par-move-to-column-all.el --- move-to-column over every width rule  -*- lexical-binding: t; -*-

;; Each line is one text, tab width, `ctl-arrow', narrowing and FORCE; the
;; vector holds, per start and goal, the value, point and current column, and
;; with FORCE the line as it was left.

(defun par-mc-texts ()
  (list
   (cons 'ascii "abc def\tgh\t\ti\n\n\tx\nlast line without newline")
   (cons 'ja "\u3042\u3044\tabc\u3093\u3001\u732b\uff21\uff71\uff12 z\n\u00e9\u00fb a\u0301b\t\u2192\u2500x")
   (cons 'ctl "a\001b\177c\rd\037\te\n\000f")
   (cons 'raw (concat "a" (string #x3fff80 #x3fffe9 #x3fffff) "b\t" (string #x85 #xa0 #x200b #x1f600) "c"))
   (cons 'uni (unibyte-string ?a #x80 #xe9 ?\t #xff ?b ?\n ?\t ?c #xa0))
   (cons 'uni-ascii (string-to-unibyte "abc\t123\n xyz"))))

(defun par-mc-case (kind text tab arrow narrow force start goal)
  (with-temp-buffer
    (when (memq kind '(uni uni-ascii)) (set-buffer-multibyte nil))
    (setq tab-width tab ctl-arrow arrow indent-tabs-mode t)
    (insert text)
    ;; Move the gap into the middle of the text.
    (goto-char (+ (point-min) (/ (buffer-size) 2)))
    (insert "x")
    (delete-region (1- (point)) (point))
    (when narrow (narrow-to-region (+ (point-min) 2) (- (point-max) 3)))
    (goto-char (cond ((eq start 'min) (point-min))
                     ((eq start 'mid) (+ (point-min) (/ (- (point-max) (point-min)) 2)))
                     (t (point-max))))
    (let ((r (move-to-column goal force)))
      (if force
          (list r (point) (current-column) (buffer-string))
        (list r (point) (current-column))))))

(let ((n 0))
  (dolist (entry (par-mc-texts))
    (dolist (shape '((8 t) (4 t) (1 t) (3 nil) (8 nil)))
      (dolist (narrow '(nil t))
        (dolist (force '(nil t other))
          (let (out)
            (dolist (start '(min mid max))
              (dolist (goal (if force '(0 3 9 20 40) '(0 1 2 3 4 5 7 8 9 11 13 16 20 40)))
                (push (par-mc-case (car entry) (cdr entry) (nth 0 shape) (nth 1 shape)
                                   narrow force start goal)
                      out)))
            (prin1 (list (car entry) shape narrow force (nreverse out)))
            (terpri)
            (setq n (1+ n)))))))
  (prin1 (list 'rows n))
  (terpri))

;; Display tables, and argument errors.
(with-temp-buffer
  (let ((table (make-display-table)))
    (aset table ?b (vector ?B ?B ?B))
    (aset table ?c (vector))
    (setq buffer-display-table table)
    (insert "abcabc\tb")
    (dolist (goal '(0 1 2 4 5 6 9 12 30))
      (goto-char 1)
      (prin1 (list goal (move-to-column goal) (point)))
      (terpri))))
(with-temp-buffer
  (insert "abc")
  (dolist (args '((-1) (1.5) ("a") (nil)))
    (prin1 (condition-case err (apply #'move-to-column args)
             (error (list (car err) (cdr err)))))
    (terpri)))
