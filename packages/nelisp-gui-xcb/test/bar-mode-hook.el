;;; bar-mode-hook.el --- bar modes after their hooks are reset -*- lexical-binding: t -*-

;; Run by run-bar-mode-hook.py in a GUI frame, under GNU Emacs to write the
;; golden file and under NeLisp to compare.  A user may set a mode hook with
;; `setq', dropping whatever else was on it; the bar rows and the window below
;; them must still follow the mode.

(defun bmh-note (label)
  (redisplay t)
  (write-region (format "%s %S %S top=%d\n" label
                        (frame-parameter nil 'menu-bar-lines)
                        (frame-parameter nil 'tool-bar-lines)
                        (nth 1 (window-pixel-edges)))
                nil (getenv "BMH_OUT") t 'silent))

(run-with-timer
 1 nil
 (lambda ()
   (condition-case err
       (progn
         (bmh-note "start")
         (setq menu-bar-mode-hook nil tool-bar-mode-hook nil)
         (menu-bar-mode -1) (bmh-note "menu-off")
         (menu-bar-mode 1) (bmh-note "menu-on")
         (tool-bar-mode -1) (bmh-note "tool-off")
         (tool-bar-mode 1) (bmh-note "tool-on")
         (write-region "done\n" nil (getenv "BMH_OUT") t 'silent))
     (error (write-region (format "error %S\n" err)
                          nil (getenv "BMH_OUT") t 'silent)))
   (kill-emacs 0)))
