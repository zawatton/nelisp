;;; redisplay-state.el --- Cursor, menu bar and mode-line box after timers -*- lexical-binding: t; -*-
;; Run by run-redisplay-state.py.  Writes one line per fact to the file WL_OUT.
;; Every state change happens in a timer, without input.
(defun redisplay-state-say (format &rest arguments)
  (write-region (concat (apply #'format format arguments) "\n") nil
                (getenv "WL_OUT") t 'silent))
(defvar redisplay-state-cursors nil)
(defvar redisplay-state-boxes nil)
(defvar redisplay-state-paints 0)
(defun redisplay-state-wrap (name before)
  "Call BEFORE with the arguments of every call of NAME, when NAME exists."
  (when (fboundp name)
    (let ((original (symbol-function name)))
      (fset name (lambda (&rest arguments)
                   (apply before arguments)
                   (apply original arguments))))))
(redisplay-state-wrap 'nelisp-gui-pango--draw-cursor
                      (lambda (_r cursor &rest _)
                        (push (cons (car cursor) (car (nth 4 cursor)))
                              redisplay-state-cursors)))
(defvar redisplay-state-menu nil)
(redisplay-state-wrap 'nelisp-gui-menu-paint
                      (lambda (&rest _)
                        (setq redisplay-state-menu
                              (mapcar #'car (nelisp-gui-menu--top-level-items)))))
(redisplay-state-wrap 'nelisp-gui-pango--run-box
                      (lambda (_r box &rest _)
                        (push (plist-get box :style) redisplay-state-boxes)))
(redisplay-state-wrap 'nelisp-gui-pango-paint
                      (lambda (&rest _)
                        (setq redisplay-state-paints (1+ redisplay-state-paints))))
(defvar redisplay-state-steps
  (list
   (lambda ()
     (blink-cursor-mode -1)
     (switch-to-buffer (get-buffer-create "state"))
     (fundamental-mode))
   (lambda ()
     (dotimes (i 60) (insert (format "line %d\n" i))))
   (lambda ()
     (redisplay-state-say "point follows %S"
                          (and (= (emacs-window-point (emacs-window-selected-window))
                                  (point-max))
                               t))
     (redisplay-state-say "menu %S" redisplay-state-menu)
     (setq redisplay-state-boxes nil)
     (split-window-right))
   (lambda ()
     (setq redisplay-state-cursors nil)
     (other-window 1))
   (lambda ()
     (redisplay-state-say
      "hollow cursor in other window %S"
      (let (found)
        (dolist (cursor redisplay-state-cursors)
          (when (and (not (eq (car cursor) (emacs-window-selected-window)))
                     (eq (cdr cursor) 'hollow))
            (setq found t)))
        found))
     (redisplay-state-say "button box %S"
                          (and (memq 'released-button redisplay-state-boxes) t))
     ;; The painter reads the display's color cells to realize faces.
     (redisplay-state-say "display color cells known %S"
                          (and (emacs-cc-pgtkfns-2--window-system-display
                                (selected-frame) 'display-color-cells)
                               t))
     (delete-other-windows))
   (lambda () (setq redisplay-state-paints 0))
   #'ignore #'ignore #'ignore
   (lambda ()
     (redisplay-state-say "paints while timers change nothing %S"
                          redisplay-state-paints)
     (redisplay-state-say "DONE")
     (kill-emacs))))
(defun redisplay-state-next ()
  (condition-case err
      (with-current-buffer (get-buffer-create " *state-driver*")
        ;; As a timer in any other buffer would.
        (funcall (let ((step (pop redisplay-state-steps)))
                   (lambda ()
                     (with-current-buffer (window-buffer (selected-window))
                       (funcall step))))))
    (error (redisplay-state-say "ERROR %S" err) (kill-emacs)))
  (run-with-timer 1 nil #'redisplay-state-next))
(run-with-timer 1 nil #'redisplay-state-next)
