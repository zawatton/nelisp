;;; par-langs2-comment.el --- comment commands and filling in comments -*- lexical-binding: t; -*-
(load (expand-file-name "par-langs2-common" (file-name-directory load-file-name)) nil t)

(require 'newcomment)

(defun pl2-region (beg-line end-line)
  (save-excursion
    (goto-char (point-min))
    (forward-line (1- beg-line))
    (let ((beg (point)))
      (forward-line (1+ (- end-line beg-line)))
      (buffer-substring-no-properties beg (point)))))

(defun pl2-goto (line)
  (goto-char (point-min))
  (forward-line (1- line)))

(dolist (name pl2-files)
  (pl2-with-file name
    (pl2-say "== %s %S" name major-mode)
    (pl2-say "vars %S %S %S %S" comment-start comment-end comment-style
             comment-column)
    (let ((text (buffer-string))
          (inhibit-message t))
      (pl2-try "comment-region"
        (pl2-goto 8)
        (let ((beg (point)))
          (forward-line 5)
          (comment-region beg (point))
          (pl2-say "%S" (pl2-region 8 13))
          (goto-char beg)
          (forward-line 5)
          (let ((end (point)))
            (uncomment-region beg end)
            (pl2-say "%S" (pl2-region 8 13)))))
      (erase-buffer) (insert text)
      (pl2-try "comment-line"
        (pl2-goto 12)
        (comment-line 2)
        (pl2-say "%S" (pl2-region 12 15))
        (pl2-goto 12)
        (comment-line 2)
        (pl2-say "%S" (pl2-region 12 15)))
      (erase-buffer) (insert text)
      (pl2-try "comment-dwim"
        (pl2-goto 9)
        (end-of-line)
        (comment-dwim nil)
        (insert "note")
        (pl2-say "%S %d" (pl2-region 9 9) (current-column))
        (pl2-goto 9)
        (comment-kill nil)
        (pl2-say "%S" (pl2-region 9 9)))
      (erase-buffer) (insert text)
      (pl2-try "fill"
        (goto-char (point-max))
        (unless (bolp) (insert "\n"))
        (insert "\n")
        (let ((beg (point)))
          (dotimes (i 3)
            (insert comment-start
                    (if (string-suffix-p " " comment-start) "" " ")
                    "alpha beta gamma delta epsilon zeta eta theta iota kappa lambda mu nu xi omicron pi rho sigma tau upsilon phi chi psi omega number "
                    (number-to-string i)
                    (if (equal comment-end "") "" (concat " " (string-trim comment-end)))
                    "\n"))
          (goto-char beg)
          (forward-line 1)
          (forward-char 12)
          (fill-paragraph nil)
          (pl2-say "%S" (buffer-substring-no-properties beg (point-max))))))))
