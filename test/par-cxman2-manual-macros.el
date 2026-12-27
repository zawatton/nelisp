;;; generated manual examples -*- lexical-binding: t; -*-

(defun cxman2-manual-run (source lexical-p freeze-time minibuffer-input normalize-autoload)
  (let ((position 0) value failure answer
        (real-format-time-string (and freeze-time (symbol-function 'format-time-string)))
        (real-read-from-minibuffer (and minibuffer-input (symbol-function 'read-from-minibuffer)))
        (output (generate-new-buffer " *cxman2-output*")))
    (unwind-protect
        (progn
          (when minibuffer-input
            (fset 'read-from-minibuffer (lambda (&rest _) minibuffer-input)))
          (when freeze-time
            (fset 'format-time-string
                  (lambda (format &optional time zone)
                    (funcall real-format-time-string format
                             (or time (encode-time 0 0 0 1 1 2000)) zone))))
          (condition-case err
              (let ((standard-output output)
                    (messages-buffer-name (buffer-name output))
                    (message-log-max t))
                (while (< position (length source))
                  (let ((read-result (read-from-string source position)))
                    (setq value (eval (car read-result) lexical-p)
                          position (cdr read-result)))))
            (error (setq failure (list (car err) (cdr err))))
            (quit (setq failure '(quit)))
            (no-catch (setq failure (list 'no-catch err))))
          (when (and normalize-autoload (null failure))
            (setq value (list 'autoload-p (autoloadp value))))
          (setq answer
                (if failure (list 'ERR failure)
                  (list 'VALUE value (with-current-buffer output (buffer-string))))))
      (when real-format-time-string (fset 'format-time-string real-format-time-string))
      (when real-read-from-minibuffer (fset 'read-from-minibuffer real-read-from-minibuffer))
      (when (buffer-live-p output) (kill-buffer output)))
    answer))

(prin1 (list "macros:122:1" (cxman2-manual-run "(defmacro inc (var)\n(list 'setq var (list '1+ var)))\n(macroexpand '(inc r))" nil nil nil nil)))
(terpri)
(prin1 (list "macros:122:2" (cxman2-manual-run "(defmacro inc2 (var1 var2)\n(list 'progn (list 'inc var1) (list 'inc var2)))\n(macroexpand '(inc2 r s))" nil nil nil nil)))
(terpri)
(prin1 (list "macros:313:1" (cxman2-manual-run "(defmacro for (var from init to final do &rest body)\n\"Execute a simple \\\"for\\\" loop.\nFor example, (for i from 1 to 10 do (print i)).\"\n(list 'let (list (list var init))\n(cons 'while\n(cons (list '<= var final)\n(append body (list (list 'inc var)))))))\n(for i from 1 to 3 do\n(setq square (* i i))\n(princ (format \"\\n%d %d\" i square)))" nil nil nil nil)))
(terpri)
(prin1 (list "macros:313:2" (cxman2-manual-run "(let ((i 1))\n(while (<= i 3)\n(setq square (* i i))\n(princ (format \"\\n%d %d\" i square))\n(inc i)))" nil nil nil nil)))
(terpri)
(prin1 (list "macros:492:1" (cxman2-manual-run "(defmacro foo (a)\n(list 'setq (eval a) t))\n(setq x 'b)\n(foo x)" nil nil nil nil)))
(terpri)
