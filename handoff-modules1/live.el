;;; -*- lexical-binding: t; -*-
(module-load "/tmp/mt/test/src/emacs-module-resources/probe.so")
(defun live () (let (l) (mapbacktrace (lambda (ev f a fl) (push (list ev (if (symbolp f) f 'L) (if ev (length a) 'x)) l))) (prin1 (seq-take (nreverse l) 14)) (terpri)))
(live)
(probe-call (lambda () (live)))
(probe-call 'live)
(funcall 'probe-call 'live)
(mapcar 'probe-call '(live))
(funcall (symbol-function 'probe-call) 'live)
