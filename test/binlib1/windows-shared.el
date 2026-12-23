;;; windows-shared.el --- Test PE imports and exception unwinding -*- lexical-binding: t; -*-

(defun evaluate (value) (+ value (extern-call GetCurrentProcessId)))
(defun fault (address) (ptr-read-u64 address 0))
