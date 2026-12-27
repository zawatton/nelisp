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

(prin1 (list "loading:612:1" (cxman2-manual-run "(symbol-function 'run-prolog)" nil nil nil t)))
(terpri)
