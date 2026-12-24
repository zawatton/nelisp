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
;; Per-window fringes and scroll bars, by the setters and by the
;; buffer-local variables that `set-window-buffer' applies.
(defun window-geometry-decorations (tag)
  (redisplay t)
  (window-geometry-say
   "%s fringes %S bars %S body %S %S x %S %S current %S bar-width %S posn %S"
   tag (window-fringes) (window-scroll-bars) (window-body-width)
   (window-body-width nil t) (car (window-inside-pixel-edges))
   (nth 2 (window-inside-pixel-edges)) (window-current-scroll-bars)
   (window-scroll-bar-width) (posn-x-y (posn-at-point (window-start)))))
(defun window-geometry-per-window ()
  (switch-to-buffer (get-buffer-create "decorations"))
  (insert "abc\n")
  (goto-char 1)
  (window-geometry-decorations "dec-default")
  (set-window-fringes nil 16 4)
  (window-geometry-decorations "dec-fringes")
  (set-window-fringes nil nil nil)
  (set-window-scroll-bars nil 30 'left)
  (window-geometry-decorations "dec-bar30-left")
  (set-window-scroll-bars nil 0 nil)
  (window-geometry-decorations "dec-bar0")
  (set-window-scroll-bars nil nil t)
  (window-geometry-decorations "dec-bar-default")
  (setq left-fringe-width 20 right-fringe-width 0
        scroll-bar-width 24 vertical-scroll-bar 'left)
  (set-window-buffer nil (current-buffer))
  (window-geometry-decorations "dec-buffer-local")
  (set-window-margins nil 3 2)
  (window-geometry-decorations "dec-margins")
  (set-window-margins nil nil)
  (switch-to-buffer "*scratch*"))
;; Pixel borders after splits: the new window has whole columns, the old
;; one the rest.
(defun window-geometry-split-pixels (tag)
  (redisplay t)
  (window-geometry-say
   "%s borders %S body %S" tag
   (mapcar (lambda (w) (nth 2 (window-pixel-edges w))) (window-geometry-windows))
   (mapcar (lambda (w) (list (window-body-width w) (window-body-width w t)))
           (window-geometry-windows))))
(defun window-geometry-splits ()
  (split-window-right)
  (window-geometry-split-pixels "two")
  (split-window-right)
  (window-geometry-split-pixels "three")
  (balance-windows)
  (window-geometry-split-pixels "balanced")
  (delete-other-windows)
  (split-window-right 30)
  (window-geometry-split-pixels "sized30")
  (delete-other-windows)
  (split-window-right -30)
  (window-geometry-split-pixels "sized-30")
  (delete-other-windows)
  (split-window-right)
  (other-window 1)
  (split-window-right)
  (window-geometry-split-pixels "right-split")
  (delete-other-windows))
;; The realized default face: a font object, and the font's weight.
(defun window-geometry-default-font ()
  (let ((font (face-attribute 'default :font)))
    (window-geometry-say
     "default font %S weight %S %S %S foundry %S font-get %S inherited %S"
     (and (fontp font 'font-object) t)
     (face-attribute 'default :weight) (face-attribute 'default :slant)
     (face-attribute 'default :width) (face-attribute 'default :foundry)
     (and (fontp font)
          (list (font-get font :weight) (font-get font :slant)
                (font-get font :size)))
     (face-attribute 'line-number :weight nil 'default))))
;; Upward motion at a goal column over folded short headings and long
;; headings that wrap.
(defun window-geometry-folded-motion ()
  (switch-to-buffer (get-buffer-create "folded"))
  (add-to-invisibility-spec '(folded . t))
  (setq truncate-lines nil line-move-ignore-invisible t line-move-visual t)
  (dotimes (i 9)
    (insert (if (= (% i 3) 0)
                (format "* Long %d %s" i (make-string 90 ?w))
              (format "* Short %d" i)))
    (let ((start (point)))
      (insert "\nbody line\nbody line\n")
      (overlay-put (make-overlay start (if (= i 8) (point) (1- (point))))
                   'invisible 'folded)))
  (redisplay t)
  (goto-char (point-max))
  (let (positions)
    (dotimes (_ 7)
      (vertical-motion '(12 . -1))
      (redisplay t)
      (push (point) positions))
    (window-geometry-say "folded up %S" (nreverse positions)))
  (switch-to-buffer "*scratch*"))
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
  (window-geometry-default-font)
  (window-geometry-per-window)
  (window-geometry-folded-motion)
  (window-geometry-splits)
  (dolist (side '(left right nil))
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
