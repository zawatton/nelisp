;;; linux-shared.el --- Test ELF dependencies, data, and lifecycle -*- lexical-binding: t; -*-

(data-blob word (40 0 0 0 0 0 0 0) rodata)
(data-blob pointer_to_word (0 0 0 0 0 0 0 0) data ((0 word 0)))

(defun private-offset () (ptr-read-u64 (ptr-read-u64 (data-addr pointer_to_word) 0) 0))
(defun evaluate (value) (extern-call host_add (+ value (private-offset))))
(defun nelisp-library-init () (extern-call record_event 1))
(defun nelisp-library-fini () (extern-call record_event 2))
