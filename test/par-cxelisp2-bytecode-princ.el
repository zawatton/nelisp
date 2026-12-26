;;; par-cxelisp2-bytecode-princ.el --- byte-code printer parity -*- lexical-binding: t; -*-

(let* ((source "#[(x) \"\\bT\\207\" [x] 1]")
       (object (car (read-from-string source)))
       (readable (prin1-to-string object))
       (plain (with-temp-buffer
                (princ object (current-buffer))
                (buffer-string))))
  (prin1 (list source readable plain))
  (terpri))
