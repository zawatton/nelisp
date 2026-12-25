;;; buffer-search1.el --- Buffer search and excursion timings -*- lexical-binding: t; -*-
;; Run from a reinitialized baked dump and with GNU Emacs 31.1 -Q --batch.
;; BUFFER_SEARCH_JOURNAL optionally supplies the journal used at point 356112.
(defmacro bs-time (label count &rest body)
  `(let (samples)
     ;; Warm the matcher and record the median of three runs.
     ,@body
     (dotimes (_ 3)
       (let ((start (float-time)))
         (dotimes (_ ,count) ,@body)
         (push (/ (* 1e6 (- (float-time) start)) ,count) samples)))
     (princ (format "%s %.2f us\n" ,label (nth 1 (sort samples #'<))))))
(dolist (body '("日本語の本文テキストです some body\n"
                "abcdefghijkl some body\n"))
  (with-temp-buffer
    (dotimes (i 150)
      (insert "* heading " (number-to-string i) "\n")
      (dotimes (_ 100) (insert body)))
    (princ (format "buffer %d %S\n" (buffer-size) (aref body 0)))
    (dolist (pos (list 20000 200000 400000))
      (goto-char pos)
      (bs-time (format "%d literal-back" pos) 12 (save-excursion (search-backward "\n* " nil t)))
      (bs-time (format "%d regexp-back" pos) 12 (save-excursion (re-search-backward "^\\* " nil t)))
      (bs-time (format "%d regexp-forward" pos) 30 (save-excursion (re-search-forward "^\\* " nil t)))
      (bs-time (format "%d looking-at" pos) 100 (looking-at "^\\*")))
    ;; The same underlying buffer and text, exactly 500 chars scanned on each miss.
    (dolist (pos (list 5000 50000 150000 250000 (point-max)))
      (let ((bound (- pos 500)))
        (goto-char pos)
        (bs-time (format "%d fixed-distance miss" pos) 12
          (re-search-backward "absent-string" bound t))
        (bs-time (format "%d empty excursion" pos) 1000 (save-excursion))
        (bs-time (format "%d excursion moving point" pos) 1000
          (save-excursion (goto-char bound)))
        (bs-time (format "%d raw point-marker" pos) 1000
          (let ((m (point-marker))) (set-marker m nil)))
        (bs-time (format "%d unwind-protect" pos) 1000 (unwind-protect nil nil))
        (bs-time (format "%d anchored start conversion" pos) 200
          (looking-at "^\\*"))))))
(dolist (tail '(100 100000 500000))
  (with-temp-buffer
    (insert (make-string 20000 ?日) (make-string tail ?日))
    (goto-char 20001)
    (let ((start (float-time)))
      (looking-at "^\\*")
      (princ (format "cold looking-at with %d trailing chars %.2f us\n"
                     tail (* 1e6 (- (float-time) start)))))
    (bs-time (format "looking-at with %d trailing chars" tail) 200
      (looking-at "^\\*"))))
(with-temp-buffer
  (let ((journal (getenv "BUFFER_SEARCH_JOURNAL")))
    (if journal
        (insert-file-contents journal)
      (let ((fill (concat "\n" (make-string 4274 ?日) "\n")))
        (dotimes (n 125) (insert "* heading " (number-to-string n) fill))))
    (goto-char (if journal 356112 8575))
    (bs-time (if journal "journal backward" "synthetic journal backward") 20
      (save-excursion (re-search-backward "\\(?:^\\*\\{1\\} \\)" nil t)))))
(dolist (count '(0 10000))
  (with-temp-buffer
    (insert "x")
    (let ((markers nil))
      (dotimes (_ count) (push (point-marker) markers))
      (bs-time (format "excursion with %d existing markers" (length markers)) 1000
        (save-excursion (goto-char (point-min)))))))
(bs-time "empty timing loop" 2000 nil)
(princ "BENCH-DONE\n")
