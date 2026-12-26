;;; windows-shared.el --- Test PE imports and exception unwinding -*- lexical-binding: t; -*-

(defun evaluate (value) (+ value (extern-call GetCurrentProcessId)))
(defun fault (address) (ptr-read-u64 address 0))
;; ANSWER-POINTER holds an absolute address, so moving the DLL must fix it up.
(data-blob answer_word (42 0 0 0 0 0 0 0) rodata)
(data-blob answer_pointer (0 0 0 0 0 0 0 0) data ((0 answer_word 0)))
(defun answer () (ptr-read-u64 (ptr-read-u64 (data-addr answer_pointer) 0) 0))
