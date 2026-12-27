;;; par-langs2-sexp.el --- beginning-of-defun, end-of-defun and forward-sexp -*- lexical-binding: t; -*-
(load (expand-file-name "par-langs2-common" (file-name-directory load-file-name)) nil t)

(dolist (name pl2-files)
  (pl2-with-file name
    (pl2-say "== %s %S" name major-mode)
    (pl2-try "bod"
      (goto-char (point-max))
      (let ((n 0) acc (last (point)))
        (while (and (< n 200) (beginning-of-defun) (< (point) last))
          (setq last (point) n (1+ n))
          (push (pl2-pos (point)) acc))
        (pl2-say "bod %s" (mapconcat #'identity (nreverse acc) " "))))
    (pl2-try "eod"
      (goto-char (point-min))
      (let ((n 0) acc (last (point)))
        (while (and (< n 200) (not (eobp))
                    (progn (end-of-defun) (> (point) last)))
          (setq last (point) n (1+ n))
          (push (pl2-pos (point)) acc))
        (pl2-say "eod %s" (mapconcat #'identity (nreverse acc) " "))))
    (goto-char (point-min))
    (let ((line 1) acc)
      (while (not (eobp))
        (back-to-indentation)
        (unless (eolp)
          (push (format "%d>%s" line
                        (condition-case err
                            (save-excursion (forward-sexp) (pl2-pos (point)))
                          (error (format "%S" (car err)))))
                acc)
          (push (format "%d<%s" line
                        (condition-case err
                            (save-excursion (end-of-line) (backward-sexp) (pl2-pos (point)))
                          (error (format "%S" (car err)))))
                acc))
        (forward-line 1)
        (setq line (1+ line)))
      (pl2-say "sexp %s" (mapconcat #'identity (nreverse acc) " ")))))
