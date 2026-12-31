;;; canvas-screenshot.el --- Scenes for run-canvas-screenshot.py -*- lexical-binding: t; -*-

;; Loaded by GNU Emacs 32 and by the GUI image alike.  The driver sets
;; `canvas-shot-directory', then calls `canvas-shot-start'.  Each scene
;; writes ready-N and waits for go-N before the next one is set up.

(defvar canvas-shot-directory nil)
(defvar canvas-shot-scene 0)
(defvar canvas-shot-vector nil)
(defvar canvas-shot-image nil)

(defun canvas-shot-pixel (x y shift)
  "Return the saturated colour of pixel X, Y; SHIFT rotates the palette.
The alpha byte varies: neither editor may blend it."
  (logior (ash (* 64 (% (+ x y) 4)) 24)
          (nth (% (+ (/ x 6) (/ y 5) (if (= (% (+ x (* 3 y)) 11) 0) 1 0) shift) 5)
               '(#xff0000 #x00c000 #x0000ff #xe0a000 #xc000c0))))

(defun canvas-shot-fill (vector x0 y0 x1 y1 shift)
  (let ((y y0))
    (while (< y y1)
      (let ((x x0))
        (while (< x x1)
          (aset vector (+ x (* y 60)) (canvas-shot-pixel x y shift))
          (setq x (1+ x))))
      (setq y (1+ y)))))

(defun canvas-shot-bytes (vector)
  "Return VECTOR of pixels as a little endian unibyte string."
  (let ((rows nil) (y 0))
    (while (< y 40)
      (let ((bytes nil) (x 59))
        (while (>= x 0)
          (let ((p (aref vector (+ x (* y 60)))))
            (setq bytes (append (list (% p 256) (% (/ p 256) 256)
                                      (% (/ p 65536) 256) (/ p 16777216))
                                bytes)))
          (setq x (1- x)))
        (push (apply #'unibyte-string bytes) rows))
      (setq y (1+ y)))
    (apply #'concat (nreverse rows))))

(defun canvas-shot-show (id data scale)
  (setq canvas-shot-image
        (list 'image :type 'canvas :id id :data-width 60 :data-height 40
              :data data :scale scale))
  (switch-to-buffer "*canvas-shot*")
  (erase-buffer)
  (insert "before ")
  (insert (propertize "#" 'display canvas-shot-image))
  (insert " after\nnext line\n")
  (goto-char (point-min)))

(defun canvas-shot-set-up (scene)
  (cond
   ((= scene 1)
    (canvas-shot-fill canvas-shot-vector 0 0 60 40 0)
    (canvas-shot-show 'vector canvas-shot-vector 1))
   ((= scene 2)
    (canvas-shot-show 'string (canvas-shot-bytes canvas-shot-vector) 1))
   ((= scene 3)
    (canvas-shot-show 'scaled canvas-shot-vector 2))
   ((= scene 4)
    (canvas-shot-show 'refresh canvas-shot-vector 1)
    (redisplay)
    (canvas-shot-fill canvas-shot-vector 0 0 60 40 2)
    (canvas-refresh canvas-shot-image t))
   ((= scene 5)
    (canvas-shot-fill canvas-shot-vector 10 8 34 29 3)
    (canvas-refresh canvas-shot-image t))))

(defun canvas-shot-file (name)
  (expand-file-name (format "%s-%d" name canvas-shot-scene)
                    canvas-shot-directory))

(defun canvas-shot-next ()
  (setq canvas-shot-scene (1+ canvas-shot-scene))
  (condition-case error
      (progn
        (canvas-shot-set-up canvas-shot-scene)
        (redisplay)
        (write-region "" nil (canvas-shot-file "ready") nil 'silent))
    (error (write-region (format "%S" error) nil (canvas-shot-file "error")
                         nil 'silent)))
  (canvas-shot-wait))

(defun canvas-shot-wait ()
  (if (file-exists-p (canvas-shot-file "go"))
      (if (< canvas-shot-scene 5) (canvas-shot-next) (kill-emacs))
    (run-with-timer 0.2 nil #'canvas-shot-wait)))

(defun canvas-shot-start ()
  (setq canvas-shot-vector (make-vector (* 60 40) 0))
  (when (fboundp 'blink-cursor-mode) (ignore-errors (blink-cursor-mode -1)))
  (run-with-timer 1 nil #'canvas-shot-next))

(provide 'canvas-screenshot)
;;; canvas-screenshot.el ends here
