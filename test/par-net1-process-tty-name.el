;;; par-net1-process-tty-name.el --- terminal name of a process -*- lexical-binding: t; -*-

;; The number of the terminal differs from run to run.
(defun par-net1-tty--name (value)
  (if (and (stringp value) (string-match "\\`/dev/pts/[0-9]+\\'" value))
      'pts
    value))

(defun par-net1-tty--row (kind &rest arguments)
  (let ((process (apply #'make-process :name "tty" :command '("sleep" "5")
                        :noquery t arguments)))
    (unwind-protect
        (prin1 (list kind
                     (par-net1-tty--name (process-tty-name process))
                     (par-net1-tty--name (process-tty-name process 'stdin))
                     (par-net1-tty--name (process-tty-name process 'stdout))
                     (par-net1-tty--name (process-tty-name process 'stderr))
                     (condition-case err (process-tty-name process 'other)
                       (error err))))
      (delete-process process))
    (terpri)))

(par-net1-tty--row 'pty :connection-type 'pty)
(par-net1-tty--row 'pipe :connection-type 'pipe)
(let ((errors (generate-new-buffer " *tty-stderr*")))
  (par-net1-tty--row 'pty-stderr :connection-type 'pty :stderr errors)
  (let ((pipe (get-buffer-process errors)))
    (when pipe (delete-process pipe)))
  (kill-buffer errors))
(par-net1-tty--row 'mixed :connection-type '(pipe . pty))
(par-net1-tty--row 'mixed-in :connection-type '(pty . pipe))

;;; par-net1-process-tty-name.el ends here
