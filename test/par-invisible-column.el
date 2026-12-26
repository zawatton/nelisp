;;; par-invisible-column.el --- columns over invisible text -*- lexical-binding: t -*-

;;; Code:

(dolist (col '(0 3 8 9 12 16 20))
  (with-temp-buffer
    (insert "\txxx\tLine starting with INVISIBLE text after TAB\n")
    (add-text-properties 6 25 '(invisible t))
    (add-text-properties 2 5 '(invisible t))
    (goto-char (point-min))
    (prin1 (list col (move-to-column col) (point) (current-column))) (terpri)))
(with-temp-buffer
  (insert "abcdef")
  (add-text-properties 3 5 '(invisible t))
  (dolist (p '(1 3 4 5 7)) (goto-char p) (prin1 (current-column)))
  (terpri)
  (dolist (col '(1 2 3 4 9)) (goto-char 1) (prin1 (list (move-to-column col) (point))))
  (terpri)
  (setq buffer-invisibility-spec '(other))
  (goto-char 6) (prin1 (current-column)) (terpri))

;;; par-invisible-column.el ends here

(dolist (case '(("\t\t" 12 3) ("\t" 7 2)))
  (with-temp-buffer
    (insert (car case) "Line starting with hidden text\n")
    (add-text-properties (nth 2 case) (+ (nth 2 case) 19) '(invisible t))
    (goto-char (point-min))
    (prin1 (list (move-to-column (nth 1 case) t) (point)
                 (buffer-substring-no-properties 1 12)))
    (terpri)))
