;;; par-embark-match-data.el --- Match register restore and failure parity -*- lexical-binding: t; -*-

(set-match-data '(1 2 3 4))
(prin1 (match-data t))
(terpri)
(prin1 (condition-case err (set-match-data '(5 6 bad 9))
         (error err)))
(terpri)
(prin1 (match-data t))
(terpri)
(set-match-data nil)
(prin1 (match-data t))
(terpri)

(with-temp-buffer
  (insert "abc")
  (let ((start (copy-marker 1)) (end (copy-marker 3)))
    (set-match-data (list start end) t)
    (prin1 (list (butlast (match-data t))
                 (eq (car (last (match-data t))) (current-buffer))
                 (marker-position start)
                 (marker-position end)))
    (terpri)))
