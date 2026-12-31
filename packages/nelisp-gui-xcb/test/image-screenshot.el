;;; image-screenshot.el --- Scenes for run-image-screenshot.py -*- lexical-binding: t; -*-

;; Loaded by GNU Emacs 32 and by the GUI image alike.  The driver sets
;; `image-shot-directory', which holds the generated fixtures, then calls
;; `image-shot-start'.  Each scene shows its images between two marker
;; lines, writes ready-N and waits for go-N.

(defvar image-shot-directory nil)
(defvar image-shot-scene 0)
(defconst image-shot-scenes 12)

(defun image-shot-file (name)
  (expand-file-name name image-shot-directory))

(defun image-shot-bytes (name)
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert-file-contents-literally (image-shot-file name))
    (buffer-string)))

(defun image-shot-image (name &rest properties)
  (apply #'create-image (image-shot-file name) nil nil properties))

(defun image-shot-insert (&rest images)
  (dolist (image images)
    (insert (propertize "#" 'display image))))

(defun image-shot-set-up (scene)
  (cond
   ((= scene 1) (image-shot-insert (image-shot-image "alpha.png")))
   ((= scene 2) (image-shot-insert (image-shot-image "palette.png")))
   ((= scene 3) (image-shot-insert (image-shot-image "grey.png")
                                   (image-shot-image "grey-alpha.png")
                                   (image-shot-image "deep.png")))
   ((= scene 4) (image-shot-insert (image-shot-image "rgb.png" :scale 2)
                                   (image-shot-image "rgb.png" :width 25)))
   ((= scene 5) (image-shot-insert
                 (image-shot-image "rgb.png" :max-width 20)
                 (image-shot-image "rgb.png" :max-height 12)
                 (image-shot-image "rgb.png" :height 45 :max-width 10)))
   ((= scene 6) (image-shot-insert
                 (image-shot-image "rgb.png" :margin 5 :ascent 'center)
                 (image-shot-image "alpha.png" :margin '(3 . 7) :ascent 100
                                   :background "blue")))
   ((= scene 7) (image-shot-insert (image-shot-image "missing.png")
                                   (image-shot-image "rgb.png")))
   ((= scene 8) (image-shot-insert
                 (image-shot-image "damaged.png")
                 (image-shot-image "not.png" :width 50 :height 20)))
   ((= scene 9) (image-shot-insert
                 (create-image (image-shot-bytes "rgb.png") 'png t)
                 (create-image (image-shot-bytes "palette.png") 'png t)))
   ((= scene 10) (image-shot-insert (image-shot-image "wide.png")))
   ((= scene 11) (image-shot-insert (image-shot-image "bitmap.pbm")))
   ((= scene 12)
    (insert-image (image-shot-image "rgb.png"))
    (put-image (image-shot-image "grey.png") (point)))))

(defun image-shot-show (scene)
  (switch-to-buffer "*image-shot*")
  (erase-buffer)
  (remove-images (point-min) (point-max))
  (setq truncate-lines t)
  (let ((marker (create-image (image-shot-file "marker.png") 'png nil
                              :scale 1 :ascent 100)))
    (image-shot-insert marker)
    (insert "\n")
    (image-shot-set-up scene)
    (insert "\n")
    (image-shot-insert (append marker nil))
    (insert "\n\n")))

(defun image-shot-next ()
  (setq image-shot-scene (1+ image-shot-scene))
  (condition-case error
      (progn
        (image-shot-show image-shot-scene)
        (redisplay)
        (write-region "" nil (image-shot-file
                              (format "ready-%d" image-shot-scene))
                      nil 'silent))
    (error (write-region (format "%S" error) nil
                         (image-shot-file (format "error-%d" image-shot-scene))
                         nil 'silent)))
  (image-shot-wait))

(defun image-shot-wait ()
  (if (file-exists-p (image-shot-file (format "go-%d" image-shot-scene)))
      (if (< image-shot-scene image-shot-scenes)
          (image-shot-next)
        (with-current-buffer "*Messages*"
          (write-region (point-min) (point-max) (image-shot-file "messages")
                        nil 'silent))
        (kill-emacs))
    (run-with-timer 0.2 nil #'image-shot-wait)))

(defun image-shot-start ()
  (when (fboundp 'blink-cursor-mode) (ignore-errors (blink-cursor-mode -1)))
  (run-with-timer 1 nil #'image-shot-next))

(provide 'image-screenshot)
;;; image-screenshot.el ends here
