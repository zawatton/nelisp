;;; par-textprop-random.el --- 2400 mixed text-property operations -*- lexical-binding: t; -*-
(require (quote cl-lib))
;; A deterministic generator drives put, add (with append), remove, insert, delete, undo,
;; copy between buffers and next/previous change with limits; the property runs of both
;; buffers are printed every 100 operations and at the end, and compared with GNU's golden.
(let ((seed 12345) (n 0) (names '(a b c face d)) (vals '(1 2 nil x "s" (p q))))
  (cl-flet ((rnd (m) (setq seed (% (+ (* seed 1103515245) 12345) 2147483648))
              (% (/ seed 65536) m)))
    (cl-labels
        ((runs (buf)
           ;; Properties per character, plists sorted by key: GNU and NeLisp may split
           ;; intervals differently, the per-character view is what Lisp code sees.
           (with-current-buffer buf
             (let ((pos (point-min)) out)
               (while (< pos (point-max))
                 (let ((pl (text-properties-at pos)) pairs)
                   (while pl (push (cons (car pl) (cadr pl)) pairs) (setq pl (cddr pl)))
                   (push (cons pos (sort pairs (lambda (x y) (string< (symbol-name (car x)) (symbol-name (car y)))))) out))
                 (setq pos (1+ pos)))
               (nreverse out))))
         (rpos (buf) (with-current-buffer buf
                       (let* ((a (+ (point-min) (rnd (1+ (- (point-max) (point-min))))))
                              (b (+ (point-min) (rnd (1+ (- (point-max) (point-min)))))))
                         (list (min a b) (max a b)))))
         (rprop () (nth (rnd 5) names))
         (rval () (nth (rnd 6) vals)))
      (let ((b1 (generate-new-buffer " tp1")) (b2 (generate-new-buffer " tp2")) (acc 0) (qlog nil))
        (dolist (b (list b1 b2))
          (with-current-buffer b (buffer-enable-undo) (insert "abcdefghijklmnopqrstuvwxyz0123456789")))
        (while (< n 2400)
          (let* ((buf (if (= 0 (rnd 3)) b2 b1)) (op (rnd 14)) (r (rpos buf)) (s (car r)) (e (cadr r)))
            (with-current-buffer buf
              (condition-case err
                  (pcase op
                    (0 (put-text-property s e (rprop) (rval)))
                    (1 (add-text-properties s e (list (rprop) (rval) (rprop) (rval))))
                    (2 (add-face-text-property s e (nth (rnd 3) '(bold italic underline)) (= 0 (rnd 2))))
                    (3 (remove-text-properties s e (list (rprop) nil)))
                    (4 (set-text-properties s e (if (= 0 (rnd 2)) nil (list (rprop) (rval)))))
                    (5 (when (< (buffer-size) 150) (goto-char s) (insert (propertize "XY" (rprop) (rval)))))
                    (6 (when (< (buffer-size) 150) (goto-char s) (insert "ZZZ")))
                    (7 (when (> (- (point-max) (point-min)) 12) (delete-region s (min e (+ s 5)))))
                    (8 (let ((str (buffer-substring s (min e (+ s 20)))))
                         (with-current-buffer (if (eq buf b1) b2 b1)
                           (when (< (buffer-size) 150) (goto-char (+ (point-min) (rnd (1+ (- (point-max) (point-min))))))
                           (insert str)))))
                    (9 (push (list (next-property-change s nil e) (previous-property-change e nil s)
                                   (next-single-property-change s (rprop) nil e)
                                   (previous-single-property-change e (rprop) nil s)
                                   (next-property-change s) (next-single-property-change s (rprop)))
                             qlog))
                    (10 (push (list (text-property-any s e (rprop) (rval)) (text-property-not-all s e (rprop) (rval))) qlog))
                    (11 (undo-boundary) (condition-case nil (primitive-undo 1 buffer-undo-list) (error nil)))
                    (12 (setq acc (+ acc (length (format "%S" (get-char-property s (rprop)))))))
                    (13 (setq acc (+ acc (length (format "%S" (get-text-property (max (point-min) (1- e)) (rprop))))))))
                (error (setq acc (+ acc 7))))))
          (setq n (1+ n))
          (when (= 0 (% n 400))
            (prin1 (list n acc (reverse qlog) (runs b1) (runs b2))) (terpri) (setq qlog nil)))
        (prin1 (list 'final acc (with-current-buffer b1 (buffer-string)) (with-current-buffer b2 (buffer-string))))
        (terpri)))))
