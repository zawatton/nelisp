;;; retained-paint.el --- retained paints against full repaints  -*- lexical-binding: t -*-
;; Keys go through the command loop in synthetic Japanese text, optionally with
;; 1.5-height headings.  After each key the screen is shot as painted (idle),
;; then after a forced full repaint (full).  RP_KEYS: key codes; RP_HEAD: any
;; value adds headings.  Shots go next to WL_OUT, which gets the key count.
(defvar retained-paint-steps nil)
(defvar retained-paint-count 0)
(defun retained-paint-shot (name)
  (call-process "xwd" nil nil nil "-root" "-silent" "-out"
                (concat (getenv "WL_OUT") "." name ".xwd")))
(defun retained-paint-next ()
  (if (null retained-paint-steps)
      (progn (write-region (format "keys %d\nDONE\n" retained-paint-count) nil (getenv "WL_OUT"))
             (kill-emacs 0))
    (funcall (pop retained-paint-steps))
    (run-with-timer 0.4 nil #'retained-paint-next)))
(defun retained-paint-key-steps (key)
  (list (lambda () (setq unread-command-events (list key)))
        (lambda () (retained-paint-shot (format "%03d-idle" retained-paint-count)))
        (lambda ()
          (setq nelisp-gui-pango-force-paint t)
          (redraw-frame)
          (setf (emacs-redisplay-glyph-matrix-fingerprint
                 (emacs-redisplay-glyph-matrix nelisp-gui-frontend--redisplay (selected-window)))
                nil)
          (redisplay t))
        (lambda () (retained-paint-shot (format "%03d-full" retained-paint-count))
          (setq retained-paint-count (1+ retained-paint-count)))))
(run-with-timer 0.5 nil
 (lambda ()
   (condition-case err
       (progn
         (ignore-errors (blink-cursor-mode -1))
         (menu-bar-mode -1) (tool-bar-mode -1)
         (switch-to-buffer (get-buffer-create "retained"))
         (dotimes (i 120)
           (insert (if (and (getenv "RP_HEAD") (= 0 (% i 4)))
                       (propertize (format "%d 見出しの行 heading\n" i) 'face '(:height 1.5))
                     (format "%d 行目の日本語の文章です words\n" i))))
         (goto-char (point-min)) (forward-line 3)
         (dolist (key (mapcar #'string-to-number (split-string (getenv "RP_KEYS"))))
           (setq retained-paint-steps (append retained-paint-steps (retained-paint-key-steps key))))
         (run-with-timer 0.5 nil #'retained-paint-next))
     (error (write-region (format "ERROR %S\n" err) nil (getenv "WL_OUT")) (kill-emacs 1)))))
;;; retained-paint.el ends here
