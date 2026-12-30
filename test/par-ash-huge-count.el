;;; par-ash-huge-count.el --- ash with a bignum count -*- lexical-binding: t -*-

;;; Code:

(dolist (value (list 0 1 -1 1000 -1000 (* 2 most-positive-fixnum) (* 2 most-negative-fixnum)))
  (dolist (count (list (* 2 most-positive-fixnum) (* 2 most-negative-fixnum)))
    (prin1 (condition-case error (ash value count) (error error)))
    (terpri)))
(prin1 (condition-case error (ash 1 1.0) (error error)))
(terpri)

;;; par-ash-huge-count.el ends here
