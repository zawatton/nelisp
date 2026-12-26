;;; common.el --- shared setup of the screen scenarios -*- lexical-binding: t; -*-
(setq inhibit-startup-screen t ring-bell-function #'ignore)
(menu-bar-mode -1)
;; run.py sends C-c d once the editor is up, so the scenario runs as a
;; command does, on a frame of its final size.
(defun s-run ()
  (interactive)
  ;; DISP1_PATCH tries new definitions without a new runtime dump.
  (let ((patch (getenv "DISP1_PATCH")))
    (unless (member patch '(nil "")) (load patch nil t)))
  (load (getenv "DISP1_SCENARIO") nil t))
(global-set-key "\C-cd" #'s-run)
(defun s-buffer (&rest text)
  (switch-to-buffer (get-buffer-create "scene"))
  (erase-buffer)
  (dolist (part text) (insert part))
  (goto-char (point-min)))
(defun s-lines (n)
  (let (out)
    (dotimes (i n)
      (push (format "line %02d %s\n" i (make-string (% (* 7 i) 30) ?a)) out))
    (apply #'concat (nreverse out))))
