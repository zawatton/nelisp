;;; program.el --- Test Windows programs and their resources -*- lexical-binding: t; -*-

;; The exit code is 42 when the absolute pointer works at the load address,
;; and the program finds its own icon group, version and manifest.
(data-blob seven_word (7 0 0 0 0 0 0 0) rodata)
(data-blob seven_pointer (0 0 0 0 0 0 0 0) data ((0 seven_word 0)))
(defun has-resource (id type) (if (= (extern-call FindResourceW 0 id type) 0) 0 1))
(defun main ()
  (+ (* 5 (ptr-read-u64 (ptr-read-u64 (data-addr seven_pointer) 0) 0))
     (+ (has-resource 1 14) (+ (* 2 (has-resource 1 16)) (* 4 (has-resource 1 24))))))
