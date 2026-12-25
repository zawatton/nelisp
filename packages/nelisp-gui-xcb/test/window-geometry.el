;;; window-geometry.el --- Total width, pixel edges and scroll bars -*- lexical-binding: t; -*-
;; Run by run-window-geometry.py.  Writes one line per fact to the file WL_OUT.
(defun window-geometry-say (format &rest arguments)
  (write-region (concat (apply #'format format arguments) "\n") nil
                (getenv "WL_OUT") t 'silent))
(defun window-geometry-windows ()
  (window-list nil 'nomini (frame-first-window)))
(defun window-geometry-dump (tag)
  (redisplay t)
  (dolist (w (window-geometry-windows))
    ;; A fresh GNU frame of 752 pixels and 9-pixel cells reports 83 total
    ;; columns and 84 after a split and `delete-other-windows': accept both
    ;; for the first dump only.
    (window-geometry-say "%s total %S pixel %S body %S bar %S" tag
                         (if (equal tag "one")
                             (and (memq (window-total-width w) '(83 84)) t)
                           (window-total-width w))
                         (window-pixel-edges w)
                         (window-inside-pixel-edges w)
                         (window-current-scroll-bars w))))
(defun window-geometry-near (value gnu)
  (<= (abs (- value gnu)) 2))
(defun window-geometry-private ()
  (window-geometry-say
   "window parameters %S"
   (mapcar #'window-parameters (window-geometry-windows)))
  (window-geometry-say
   "private frame parameters %S"
   (delq nil (mapcar (lambda (key)
                       (and (or (assq key (frame-parameters))
                                (frame-parameter nil key))
                            key))
                     '(tabs char-width char-height pixel-width pixel-height
                       pixel-extra-width pixel-provider menu-bar-pixel-height
                       display-color-cells display-depth)))))
(defun window-geometry-run ()
  (delete-other-windows)
  (window-geometry-private)
  (window-geometry-say "frame %d cols %d cw %d" (frame-pixel-width)
                       (frame-width) (frame-char-width))
  (window-geometry-dump "one")
  (split-window-right)
  (redisplay t)
  ;; GNU gives the two halves 374 and 378 pixels.  The painter here may
  ;; place the boundary 2 pixels away, so the split is checked for that
  ;; tolerance and for the order of the two bodies, not for exact edges.
  (let* ((left (car (window-geometry-windows)))
         (right (cadr (window-geometry-windows)))
         (a (window-pixel-edges left))
         (b (window-pixel-edges right))
         (body-a (window-inside-pixel-edges left))
         (body-b (window-inside-pixel-edges right)))
    (window-geometry-say "split totals %d %d" (window-total-width left)
                         (window-total-width right))
    (window-geometry-say "split outer %d %d adjacent %S" (car a) (nth 2 b)
                         (= (nth 2 a) (car b)))
    (window-geometry-say "split near GNU %S %S %S"
                         (window-geometry-near (nth 2 a) 374)
                         (window-geometry-near (nth 2 body-a) 350)
                         (window-geometry-near (car body-b) 382))
    (window-geometry-say "split body order %S" (< (nth 2 body-a) (car body-b)))
    (window-geometry-say "split body end %d" (nth 2 body-b)))
  (window-geometry-private)
  (delete-other-windows)
  (dolist (side '(left nil right))
    (set-frame-parameter nil 'vertical-scroll-bars side)
    (if side
        (window-geometry-dump (format "bar-%s" side))
      ;; Whether removing the bar narrows the frame depends on the history
      ;; of GNU's frame resizes, so only the relation inside the window is
      ;; checked: the body ends one right fringe before the window does.
      (redisplay t)
      (window-geometry-say "bar-nil bars %S body %d %d"
                           (window-current-scroll-bars)
                           (car (window-inside-pixel-edges))
                           (- (nth 2 (window-pixel-edges))
                              (nth 2 (window-inside-pixel-edges)))))))
(run-with-timer 60 nil (lambda () (window-geometry-say "WATCHDOG") (kill-emacs 1)))
(run-with-timer 2 nil
  (lambda ()
    (condition-case err (window-geometry-run)
      (error (window-geometry-say "ERROR %S" err)))
    (window-geometry-say "DONE")
    (kill-emacs 0)))
