;;; row-heights.el --- Pixel height of one-line rows by content and face -*- lexical-binding: t; -*-

;; Writes the height of rows with Latin, Japanese and mixed text in several
;; faces to WL_OUT, to compare with GNU Emacs.
(defvar rh-out "")
(defun rh-say (&rest a) (setq rh-out (concat rh-out (apply #'format a) "\n")))
(run-with-timer 1 nil
 (lambda ()
  (condition-case err
   (let ((texts '(("ascii" . "some words") ("kanji" . "日本語") ("kana" . "かなカナ") ("mixed" . "ab 日本 cd") ("punct" . "、。「」") ("wide-latin" . "ＡＢＣ") ("greek" . "αβγ") ("arrow" . "→") ("empty" . "")))
         (faces '(nil bold italic (:height 1.5) (:height 0.8) (:height 2.0))))
    (switch-to-buffer (get-buffer-create "rh"))
    (rh-say "default %dx%d" (frame-char-width) (frame-char-height))
    (dolist (face faces)
      (dolist (text texts)
        (erase-buffer)
        (insert (if face (propertize (cdr text) 'face face) (cdr text)) "\nnext\n")
        (goto-char (point-min)) (redisplay t)
        (let* ((y (cdr (posn-x-y (posn-at-point (save-excursion (goto-char (point-min)) (forward-line 1) (point))))))
               (pos (if (string-match "[^ -~]" (cdr text)) (1+ (match-beginning 0)) 1))
               (font (and (fboundp 'font-at) (> (length (cdr text)) 0) (ignore-errors (font-at pos (selected-window)))))
               (info (and font (fboundp 'query-font) (ignore-errors (query-font font)))))
          (ignore info)
          (rh-say "%S %s: height %s line-pixel-height %s" face (car text) y (line-pixel-height)))))
    ;; Two faces in one row: the larger height, or the larger ascent plus the larger descent?
    (dolist (pair '(((:height 1.5) "ab" nil "日本") (nil "ab" (:height 1.5) "日本") ((:height 1.2) "ab" nil "日本")))
      (erase-buffer)
      (insert (propertize (nth 1 pair) 'face (nth 0 pair)) (propertize (nth 3 pair) 'face (nth 2 pair)) "\nnext\n")
      (goto-char (point-min)) (redisplay t)
      (rh-say "pair %S: height %s" pair (line-pixel-height))))
   (error (rh-say "ERROR %S" err)))
  (rh-say "DONE") (write-region rh-out nil (getenv "WL_OUT") nil 'silent) (kill-emacs 0)))
