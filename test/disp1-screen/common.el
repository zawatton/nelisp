;;; common.el --- shared setup of the screen scenarios -*- lexical-binding: t; -*-
(setq inhibit-startup-screen t ring-bell-function #'ignore)
(menu-bar-mode -1)
;; Run the scenario once the frame has its final size.
(add-hook 'window-setup-hook
          (lambda ()
            (redisplay)
            ;; DISP1_PATCH tries new definitions without a new runtime dump.
            (let ((patch (getenv "DISP1_PATCH")))
              (unless (member patch '(nil "")) (load patch nil t)))
            (load (getenv "DISP1_SCENARIO") nil t)))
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
