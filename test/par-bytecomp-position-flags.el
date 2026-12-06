;;; par-bytecomp-position-flags.el --- Dynamic native flag cells -*- lexical-binding: t; -*-

(let ((positioned (position-symbol 'par-bytecomp-flag 5))
      (symbols-with-pos-enabled nil)
      (print-symbols-bare nil))
  (let ((outside (eq positioned 'par-bytecomp-flag)) inside changed bare)
    (catch 'leave
      (let ((symbols-with-pos-enabled t) (print-symbols-bare t))
        (garbage-collect)
        (setq inside (eq positioned 'par-bytecomp-flag)
              bare (equal (prin1-to-string positioned) "par-bytecomp-flag"))
        (setq symbols-with-pos-enabled nil)
        (setq changed (eq positioned 'par-bytecomp-flag))
        (throw 'leave nil)))
    (prin1 (list outside inside changed bare
                 (eq positioned 'par-bytecomp-flag)
                 (equal (prin1-to-string positioned) "par-bytecomp-flag")))
    (terpri)))
