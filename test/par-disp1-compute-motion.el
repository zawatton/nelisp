;;; par-disp1-compute-motion.el --- compute-motion -*- lexical-binding: t; -*-
(defun p-cm (label text &rest args)
  (with-temp-buffer
    (insert text)
    (set-window-buffer nil (current-buffer))
    (dolist (to '((0 . 0) (5 . 0) (7 . 0) (79 . 0) (0 . 1) (5 . 1) (0 . 2) (100 . 100)))
      (princ (format "%s %S %S\n" label to
                     (compute-motion 1 '(0 . 0) (point-max) to (nth 0 args) (nth 1 args) nil))))
    (princ (format "%s from %S\n" label
                   (compute-motion 3 '(2 . 0) (min 9 (point-max)) nil (nth 0 args) (nth 1 args) nil)))))
(p-cm "tab" "abc\tdef\nxy")
(p-cm "long" (concat (make-string 200 ?a) "\nxy"))
(p-cm "w10" (concat (make-string 25 ?a) "\nxy") 10)
(p-cm "w10tab" "abcdefg\thij\tklmnopqrstu\n" 10)
(p-cm "wide" "aあいうえおかきくけこさしすせそ\n" 10)
(p-cm "ctl" "a\C-a\C-a\C-a\C-a\C-a\C-a\C-a\n" 10)
(p-cm "hscroll" "abcdefghij\tklm\n" 40 '(3 . 0))
(p-cm "taboff" "ab\tcd\n" 40 '(0 . 2))
(with-temp-buffer
  (insert (make-string 30 ?a) "\nbb")
  (setq truncate-lines t)
  (dolist (to '((5 . 0) (0 . 1) (100 . 100)))
    (princ (format "trunc %S\n" (compute-motion 1 '(0 . 0) (point-max) to 10 nil nil)))))
