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

(prin1 (list "compile:51:1" (cxman2-manual-run "(defun silly-loop (n)\n\"Return the time, in seconds, to run N iterations of a loop.\"\n(let ((t1 (float-time)))\n(while (> (setq n (1- n)) 0))\n(- (float-time) t1)))" nil nil nil nil)))
(terpri)
(prin1 (list "compile:51:3" (cxman2-manual-run "(byte-compile 'silly-loop)" nil nil nil nil)))
(terpri)
(prin1 (list "compile:125:1" (cxman2-manual-run "(defun factorial (integer)\n\"Compute factorial of INTEGER.\"\n(if (= 1 integer) 1\n(* integer (factorial (1- integer)))))" nil nil nil nil)))
(terpri)
(prin1 (list "compile:125:2" (cxman2-manual-run "(byte-compile 'factorial)" nil nil nil nil)))
(terpri)
(prin1 (list "compile:182:1" (cxman2-manual-run "$ ls -l push*\n-rw-r--r-- 1 lewis lewis 791 Oct  5 20:31 push.el\n(byte-compile-file \"~/emacs/push.el\")" nil nil nil nil)))
(terpri)
(prin1 (list "compile:630:1" (cxman2-manual-run "(defun factorial (integer)\n\"Compute factorial of an integer.\"\n(if (= 1 integer) 1\n(* integer (factorial (1- integer)))))" nil nil nil nil)))
(terpri)
(prin1 (list "compile:630:2" (cxman2-manual-run "(factorial 4)" nil nil nil nil)))
(terpri)
(prin1 (list "compile:630:3" (cxman2-manual-run "(disassemble 'factorial)" nil nil nil nil)))
(terpri)
(prin1 (list "compile:685:1" (cxman2-manual-run "(defun silly-loop (n)\n\"Return time before and after N iterations of a loop.\"\n(let ((t1 (current-time-string)))\n(while (> (setq n (1- n))\n0))\n(list t1 (current-time-string))))" nil t nil nil)))
(terpri)
(prin1 (list "compile:685:2" (cxman2-manual-run "(disassemble 'silly-loop)" nil nil nil nil)))
(terpri)
