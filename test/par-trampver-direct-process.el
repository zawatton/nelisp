;;; par-trampver-direct-process.el --- Public synchronous process parity -*- lexical-binding: t; -*-

(defun par-trampver-direct-process--row (&rest values)
  (prin1 values)
  (terpri))

(let* ((root (file-name-as-directory (make-temp-file "trampver-direct-" t)))
       (default-directory root)
       (input (expand-file-name "input" root))
       (output (expand-file-name "output" root))
       (stderr (expand-file-name "stderr" root))
       (destination (generate-new-buffer " *trampver direct*")))
  (unwind-protect
      (progn
        (with-temp-file input (insert "data\n"))
        (dolist (operation '(call-process process-file))
          (par-trampver-direct-process--row
           operation 'exit (funcall operation "/bin/sh" nil nil nil "-c" "exit 130")
           (funcall operation "/bin/sh" nil nil nil "-c" "kill -TERM $$"))
          (with-temp-buffer
            (let ((status (funcall operation "/bin/sh" input (list t stderr) nil
                                   "-c" "cat; printf error >&2; exit 7"))
                  (stdout (buffer-string)))
              (erase-buffer)
              (insert-file-contents stderr)
              (par-trampver-direct-process--row operation 'streams status stdout
                                                (buffer-string))))
          (with-current-buffer destination (erase-buffer))
          (let ((status (funcall operation "/bin/cat" input destination t)))
            (par-trampver-direct-process--row
             operation 'display status
             (with-current-buffer destination (buffer-string))))
          (with-temp-buffer
            (let ((status (funcall operation "/bin/cat" input (list :file output))))
              (insert-file-contents output)
              (par-trampver-direct-process--row operation 'output-file status
                                                (buffer-string))))
          (with-temp-buffer
            (let* ((process-environment
                    (append '("TRAMPVER_NEW=value" "TRAMPVER_NEW=old"
                              "TRAMPVER_UNSET" "TRAMPVER_UNSET=old")
                            process-environment))
                   (status
                    (funcall operation "/bin/sh" nil t nil "-c"
                             "printf '%s:%s\\n' \"$TRAMPVER_NEW\" \"${TRAMPVER_UNSET-unset}\"; pwd")))
              (par-trampver-direct-process--row
               operation 'environment-and-cwd status
               (equal (buffer-string)
                      (concat "value:unset\n" (directory-file-name root) "\n")))))
          (par-trampver-direct-process--row
           operation 'missing
           (condition-case err (funcall operation "trampver-no-such-program")
             (file-missing (car err))))))
    (kill-buffer destination)
    (delete-directory root t)))

(let (events)
  (let ((process
         (make-process :name "trampver-exit" :connection-type 'pipe
                       :command '("/bin/sleep" "0.01")
                       :sentinel (lambda (_child event) (push event events))))
        (deadline (+ (float-time) 5)))
    (unwind-protect
        (progn
          (while (and (not events) (< (float-time) deadline))
            (accept-process-output process 0.05))
          (par-trampver-direct-process--row
           'wake-on-child-exit (length events) (process-live-p process)
           (process-exit-status process) (and (memq process (process-list)) t)))
      (delete-process process))))

(let (chunks events)
  (let ((process
         (make-process
          :name "trampver-reply" :connection-type 'pipe
          :command '("/bin/sh" "-c" "printf reply; read done; exit 3")
          :filter (lambda (_child chunk) (push chunk chunks))
          :sentinel (lambda (_child event) (push event events))))
        (deadline (+ (float-time) 5)))
    (unwind-protect
        (progn
          (while (and (not chunks) (< (float-time) deadline))
            (accept-process-output process 0.05))
          (par-trampver-direct-process--row
           'wake-on-small-reply (apply #'concat (nreverse chunks))
           (and (process-live-p process) t) (length events))
          (process-send-string process "done\n")
          (while (and (not events) (< (float-time) deadline))
            (accept-process-output process 0.05))
          (par-trampver-direct-process--row 'reply-child-exit
                                            (length events)
                                            (process-exit-status process)))
      (delete-process process))))

(let (chunks done)
  (let ((process
         (make-process
          :name "trampver-pty" :connection-type 'pty
          :command '("/bin/sh" "-c" "test -t 0 && test -t 1 && printf tty >/dev/tty")
          :filter (lambda (_child chunk) (push chunk chunks))
          :sentinel (lambda (_child _event) (setq done t))))
        (deadline (+ (float-time) 5)))
    (unwind-protect
        (progn
          (while (and (not done) (< (float-time) deadline))
            (accept-process-output process 0.05))
          (par-trampver-direct-process--row
           'pty-controlling-terminal (apply #'concat (nreverse chunks))
           (process-exit-status process)))
      (delete-process process))))
