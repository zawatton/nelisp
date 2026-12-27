;;; par-cxman4-read-multiple-choice.el --- multiple choice input parity -*- lexical-binding: t; -*-
(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(let ((original-read (symbol-function 'read-from-minibuffer))
      (original-exit (symbol-function 'exit-minibuffer))
      (answer nil)
      (use-dialog-box nil)
      (read-char-choice-use-read-key nil))
  (unwind-protect
      (progn
        (fset 'exit-minibuffer (lambda () (throw 'cxman4-exit nil)))
        (fset 'read-from-minibuffer
              (lambda (_prompt _initial map)
                (let ((last-command-event (if (stringp answer)
                                              (aref answer 0) answer)))
                  (catch 'cxman4-exit
                    (funcall (lookup-key map (vector last-command-event))))
                  "")))
        (setq answer "a")
        (let ((first (read-multiple-choice "Pick" '((?a "always") (?n "no")))))
          (setq answer "n")
          (let ((second (read-multiple-choice "" '((?a "always") (?n "no")))))
            (prin1 (list first second
                         (cxman4-capture-call #'read-multiple-choice "Pick")
                         (cxman4-capture-call #'read-multiple-choice "Pick"
                                              '((?a "always")) nil nil nil nil)))
            (terpri))))
    (fset 'read-from-minibuffer original-read)
    (fset 'exit-minibuffer original-exit)))
