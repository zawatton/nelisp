;;; call1-profile.el --- Callgrind windows for the call census -*- lexical-binding: t; -*-

(setq gc-cons-threshold most-positive-fixnum)
(call1-install)
;; Pay the profile driver's own lazy compilation before taking slopes.
(call1-run 'bc1 32 nil t)
(dolist (fixture call1-cases)
  (let* ((row (car fixture))
         (n (min (nth 1 fixture) 10000)))
    (call1-run row 0 nil t)
    (call1-run row n nil t)
    (princ (format "PROFILE\t%s\t%d\n" row n))))
