;;; par-window-setup-timer.el --- Due timer after a startup hook -*- lexical-binding: t; -*-
(let ((window-setup-hook nil)
      (fired nil)
      timer)
  (unwind-protect
      (progn
        (add-hook 'window-setup-hook
                  (lambda () (setq timer (run-at-time 0 nil (lambda () (setq fired t))))))
        (run-hooks 'window-setup-hook)
        (prin1 (list 'before fired)) (terpri)
        (sleep-for 0.02)
        (prin1 (list 'after fired)) (terpri))
    (when timer (cancel-timer timer))))
