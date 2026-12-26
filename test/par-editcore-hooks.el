;;; par-editcore-hooks.el --- first-change-hook and markers around short edits -*- lexical-binding: t; -*-
;; Compared with GNU Emacs byte for byte (par-editcore-hooks.gnu).
(defvar pech-log nil)
(defun pech-first () (push (list 'first (buffer-size) (buffer-modified-p)) pech-log))
(defun pech-run (label undo edit)
  (with-temp-buffer
    (insert "one two three\nfour five six\n")
    (setq buffer-undo-list undo)
    (setq pech-log nil)
    (let ((ms (mapcar (lambda (p) (copy-marker p (= 0 (% p 2)))) '(1 3 4 5 6 8 9 14 20))))
      (add-hook 'first-change-hook #'pech-first nil t)
      (dolist (modified '(nil t nil))
        (set-buffer-modified-p modified)
        (goto-char 5)
        (funcall edit)
        (princ (format "%s undo=%S mod=%S log=%S pt=%d mk=%S ul=%S\n%S\n"
                       label undo modified (reverse pech-log) (point)
                       (mapcar #'marker-position ms) buffer-undo-list (buffer-string)))
        (setq pech-log nil))
      (dolist (m ms) (set-marker m nil)))))
(dolist (undo '(t nil))
  (pech-run "insert" undo (lambda () (insert "ab")))
  (pech-run "delete" undo (lambda () (delete-region 4 8)))
  (pech-run "delete-char" undo (lambda () (delete-char 1)))
  (pech-run "inhibit" undo (lambda () (let ((inhibit-modification-hooks t)) (insert "z") (delete-region 2 4))))
  (pech-run "replace" undo
            (lambda () (goto-char 1) (when (re-search-forward "[eo]" nil t) (replace-match "XY" t t)))))
;; Many dead markers: the weak marker table shrinks while records are made.
(with-temp-buffer
  (buffer-enable-undo)
  (insert (make-string 300 ?a))
  (let ((keep (list (copy-marker 10) (copy-marker 150 t) (copy-marker 290))))
    (dotimes (_ 40)
      (dotimes (i 200) (copy-marker (1+ i)))
      (garbage-collect)
      (goto-char 145) (insert "bcd") (delete-region 146 150))
    (princ (format "keep %S size %d pt %d\n" (mapcar #'marker-position keep) (buffer-size) (point)))))
;;; par-editcore-hooks.el ends here
