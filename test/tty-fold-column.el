;;; tty-fold-column.el --- Cursor and posn beside an ellipsis -*- lexical-binding: t; -*-
;; Run with tools/tty-compare.py; tty-fold-column.gnu is GNU Emacs 31.1's.
;; tty-rows: [1, 2, 3]
;; tty-keys: ["\u001b[15~", "\u001b[15~", "\u001b[15~", "\u001b[15~", "\u001b[15~", "\u001b[15~", "\u001b[15~", "\u001b[15~", "\u001b[17~"]

(defun tty-fold-rows (spec kind end)
  "Positions of point and `posn-at-point' with a fold from 10 to END."
  (switch-to-buffer (get-buffer-create "rows"))
  (erase-buffer)
  (remove-overlays)
  (setq buffer-invisibility-spec (list 'plain (cons 'folded t)))
  (insert "* Short 1\nbody line\nbody line\n")
  (let ((end (cond ((eq end 'mid) 20) (t (- (point-max) end)))))
    (if (eq kind 'overlay)
        (overlay-put (make-overlay 10 end) 'invisible spec)
      (put-text-property 10 end 'invisible spec)))
  (mapcar (lambda (p)
            (goto-char p)
            (redisplay t)
            (cons p (posn-col-row (posn-at-point))))
          '(9 10 11 19 20 21 29 30 31)))

(defun tty-fold-run ()
  (interactive)
  (let (out)
    (dolist (spec '(folded plain))
      (dolist (kind '(overlay text))
        (dolist (end '(0 1 mid))
          (push (format "%s %s %s %S" spec kind end (tty-fold-rows spec kind end)) out))))
    (switch-to-buffer "cursor")
    (write-region (concat (mapconcat #'identity (nreverse out) "\n") "\n") nil (getenv "TTY_OUT"))))

;; The fold of the reported case, then the cursor position by position.
(switch-to-buffer (get-buffer-create "cursor"))
(setq buffer-invisibility-spec (list (cons 'folded t)))
(insert "abcdefghij\nxyz\n")
(overlay-put (make-overlay 3 7) 'invisible 'folded)
(goto-char 1)
(global-set-key (kbd "<f5>")
                (lambda ()
                  (interactive)
                  (goto-char (1+ (point)))
                  (setq disable-point-adjustment t)))
(global-set-key (kbd "<f6>") #'tty-fold-run)
(write-region "ready\n" nil (getenv "TTY_OUT"))
