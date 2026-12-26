;; forced moving collection: live graph of every class survives relocation
(defvar mv-keep nil)
(nelisp--debug-switch 11)
(let ((i 0)) (while (< i 20000)
  (push (list i (+ 0.5 i) (format "s%d" i) (make-symbol (format "u%d" i)) (vector i "v" nil t) (record 'mv i) (+ 2305843009213693952 i)) mv-keep)
  (make-vector 40 (cons i i)) (setq i (1+ i))))
(setq mv-junk (let ((l mv-keep) r (n 0)) (while l (when (= (% n 3) 0) (push (car l) r)) (setq n (1+ n) l (cdr l))) r) mv-keep nil)
(garbage-collect) (garbage-collect)
(let ((ok 0) (n 0)) (dolist (x mv-junk) (setq n (1+ n)) (let ((i (car x))) (if (and (= (nth 1 x) (+ 0.5 i)) (equal (nth 2 x) (format "s%d" i)) (equal (symbol-name (nth 3 x)) (format "u%d" i)) (equal (nth 4 x) (vector i "v" nil t)) (= (aref (nth 5 x) 1) i) (= (nth 6 x) (+ 2305843009213693952 i))) (setq ok (1+ ok))))) (princ (format "MOVE n=%d ok=%d\n" n ok)))
