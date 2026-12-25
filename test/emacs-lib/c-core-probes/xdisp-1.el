(bidi-find-overridden-directionality
  (bidi-find-overridden-directionality 1 4 "abc")
  (bidi-find-overridden-directionality 1 4 "a‮bc"))
 (bidi-resolved-levels
  (vectorp (bidi-resolved-levels))
  (bidi-resolved-levels 999))
 (buffer-text-pixel-size
  (buffer-text-pixel-size)
  (buffer-text-pixel-size (get-buffer-create " *xdisp-pixels*") nil 8 4))
 (current-bidi-paragraph-direction
  (current-bidi-paragraph-direction)
  (with-temp-buffer
    (insert "abc שלום")
    (goto-char 2)
    (setq-local bidi-paragraph-direction nil)
    (let ((redisplay--inhibit-bidi nil))
      (current-bidi-paragraph-direction)))
  (with-temp-buffer
    (insert "שלום abc")
    (goto-char 6)
    (setq-local bidi-paragraph-direction nil)
    (let ((redisplay--inhibit-bidi nil))
      (current-bidi-paragraph-direction)))
  (with-temp-buffer
    (insert "abc\nשלום\n")
    (goto-char 5)
    (setq-local bidi-paragraph-direction nil)
    (let ((redisplay--inhibit-bidi nil))
      (current-bidi-paragraph-direction)))
  (with-temp-buffer
    (insert "abc\n\nשלום\n")
    (goto-char 6)
    (setq-local bidi-paragraph-direction nil)
    (let ((redisplay--inhibit-bidi nil))
      (current-bidi-paragraph-direction)))
  (with-temp-buffer
    (insert "abc\n\nשלום\n")
    (goto-char 5)
    (setq-local bidi-paragraph-direction nil)
    (let ((redisplay--inhibit-bidi nil))
      (current-bidi-paragraph-direction)))
  (with-temp-buffer
    (insert "שלום\n\n123!?\n")
    (goto-char 9)
    (setq-local bidi-paragraph-direction nil)
    (let ((redisplay--inhibit-bidi nil))
      (current-bidi-paragraph-direction)))
  (with-temp-buffer
    (insert "abc")
    (setq-local bidi-paragraph-direction 'right-to-left)
    (let ((redisplay--inhibit-bidi nil))
      (current-bidi-paragraph-direction)))
  (with-temp-buffer
    (insert "שלום")
    (setq-local bidi-paragraph-direction nil)
    (setq-local bidi-display-reordering nil)
    (let ((redisplay--inhibit-bidi nil))
      (current-bidi-paragraph-direction)))
  (with-temp-buffer
    (insert "abc שלום")
    (narrow-to-region 5 9)
    (setq-local bidi-paragraph-direction nil)
    (let ((redisplay--inhibit-bidi nil))
      (current-bidi-paragraph-direction)))
  (with-temp-buffer
    (insert "שלום")
    (setq-local bidi-paragraph-direction nil)
    (let ((redisplay--inhibit-bidi nil))
      (current-bidi-paragraph-direction (current-buffer))))
  (condition-case err (current-bidi-paragraph-direction "bad")
    (error (list (car err) (cadr err)))))
 (display--line-is-continued-p
  (display--line-is-continued-p)
  (with-temp-buffer (insert (make-string 1000 ?x)) (display--line-is-continued-p)))
 (format-mode-line
  (format-mode-line "%b")
  (with-temp-buffer (insert "xyz") (format-mode-line "[%b] %l")))
 (get-display-property
  (get-display-property 1 'height "abc")
  (let ((s (propertize "x" 'display '(height 3)))) (get-display-property 1 'height nil '(height 3)))
  (get-display-property 1 'height nil '((height 2) (height 4)))
  (get-display-property 1 'space nil [(space :width 8)])
  (let ((s (propertize "x" 'display '(space :width 9 :height 4)))) (get-display-property 0 'space s))
  (condition-case e (get-display-property 1 'height nil [height 2]) (error (list (car e) (cadr e))))
  (condition-case e (get-display-property 2 'height "a") (error (list (car e) (cadr e)))))
 (line-pixel-height
  (line-pixel-height)
  (with-temp-buffer (insert "tall\nnext") (line-pixel-height)))
 (long-line-optimizations-p
  (long-line-optimizations-p)
  (with-temp-buffer (setq-local long-line-threshold 1) (insert "long") (long-line-optimizations-p)))
 (lookup-image-map
  (lookup-image-map nil 0 0)
  (lookup-image-map '(((rect . ((1 . 1) . (5 . 5))) id (:x 1))) 3 4)
  (let ((map '(((poly . [1 1 9 1 9 9 1 9]) polygon (:id p))
               ((rect . ((1 . 1) . (9 . 9))) rectangle (:id r)))))
    (list (lookup-image-map map 5 5) (lookup-image-map map 1 5)
          (lookup-image-map map 0 5)))
  (let ((map '(((poly . [0 0 4 3 4 0]) hit nil))))
    (mapcar (lambda (xy) (lookup-image-map map (car xy) (cdr xy)))
            '((1 . 0) (2 . 1) (3 . 2) (0 . 0))))
  (let ((map '(((poly . [0 3 4 0 4 3]) hit nil))))
    (mapcar (lambda (xy) (lookup-image-map map (car xy) (cdr xy)))
            '((1 . 2) (2 . 1) (3 . 0) (0 . 3))))
  (lookup-image-map '(((rect . ((2147483647 . 0) . (2147483647 . 0))) id nil))
                    2147483648 0)
  (lookup-image-map '(((poly . [1 1 9]) id nil)) 5 5)
  (lookup-image-map '(((poly . [1 1 x 9 9 9]) id nil)) 5 5)
  (condition-case e
      (lookup-image-map '(((rect . ((1 . 1) . (9 . 9))) id nil)) 1.5 1)
    (error (list (car e) (cadr e)))))
 (move-point-visually
  (with-temp-buffer (insert "abc") (goto-char 2) (condition-case e (move-point-visually 1) (error (list (car e) (cdr e)))))
  (with-temp-buffer (insert "abc") (goto-char 2) (condition-case e (move-point-visually -1) (error (list (car e) (cdr e))))))
 (remember-mouse-glyph
  (condition-case e (remember-mouse-glyph nil 0 0) (error (car e)))
  (let ((f (selected-frame))) (condition-case e (remember-mouse-glyph f 1 1) (error (car e)))))
