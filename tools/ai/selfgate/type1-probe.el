;;; type1-probe.el --- checked typing workloads -*- lexical-binding: t; -*-

(defun type1-loop (entry command count reset-point next)
  (dotimes (_ count)
    (when reset-point (goto-char reset-point))
    (funcall entry command)
    (when next (funcall entry next))))

(defun type1-undo-loop (entry count)
  (dotimes (_ count)
    (funcall entry 'undo)
    (setq last-command 'undo)))

(defun type1-direct (command)
  (if (eq command 'self-insert-command)
      (self-insert-command 1)
    (funcall command)))

(defun type1-direct-insert (_command)
  (self-insert-command 1))

(defun type1-sample (mode entry command count &optional untimed)
  (with-temp-buffer
    (let ((start nil) (expected nil) (expected-point nil)
          (current-prefix-arg nil) (prefix-arg nil)
          (last-command nil) (this-command nil)
          (last-command-event ?x)
          (kill-ring nil) (kill-ring-yank-pointer nil)
          (interprogram-cut-function nil) (interprogram-paste-function nil)
          (inhibit-message t) (message-log-max nil))
      (pcase command
        ('self-insert-command
         (insert ";; ")
         (setq expected (concat ";; " (make-string count ?x))
               expected-point (1+ (length expected))))
        ((or 'newline 'open-line)
         (setq expected (make-string count ?\n)
               expected-point (if (eq command 'newline) (1+ count) 1)))
        ('delete-backward-char
         (insert (make-string count ?x))
         (setq expected "" expected-point 1))
        ('kill-line
         (insert (apply #'concat (make-list count "alpha beta\n")))
         (goto-char 1)
         ;; A kill at BOL removes the text, then a kill at EOL removes LF.
         (setq expected (concat (if (= (% count 2) 0) "" "\n")
                                (apply #'concat (make-list (/ count 2) "alpha beta\n")))
               expected-point 1))
        ('kill-word
         (insert (apply #'concat (make-list count " alpha")))
         (goto-char 1)
         (setq expected "" expected-point 1))
        ('yank
         (kill-new "alpha")
         (setq expected (apply #'concat (make-list count "alpha"))
               expected-point (1+ (length expected))))
        ('kill-yank
         (insert ";; alpha beta\n")
         (setq start 4 expected ";; alpha beta\n"
               expected-point (if (> count 0) 14 (point))))
        ('undo
         (setq expected "" expected-point 1)))
      (funcall mode)
      (when (eq mode 'emacs-lisp-mode)
        (rename-buffer "type1-probe" t)
        (let ((noninteractive nil))
          (font-lock-mode 1))
        (unless font-lock-mode
          (error "Font Lock failed to enable"))
        (font-lock-ensure))
      (buffer-enable-undo)
      (setq buffer-undo-list nil)
      (when (eq command 'undo)
        (dotimes (_ count)
          (insert "x")
          (undo-boundary)))
      (let ((begin (unless untimed (float-time))))
        (cond ((eq command 'undo) (type1-undo-loop entry count))
              ((eq command 'kill-yank)
               (type1-loop entry 'kill-line count start 'yank))
              (t (type1-loop entry command count nil nil)))
        (let ((elapsed (unless untimed (- (float-time) begin))))
          (unless (and (equal (buffer-substring-no-properties (point-min) (point-max)) expected)
                       (= (point) expected-point))
            (error "%S %S %S count=%S expected size/point %S/%S, got %S/%S"
                   mode entry command count (length expected) expected-point
                   (buffer-size) (point)))
          elapsed)))))

(defun type1-timings ()
  (let ((gc-cons-threshold most-positive-fixnum))
    (dolist (mode '(fundamental-mode emacs-lisp-mode))
      (dolist (entry '(type1-direct call-interactively command-execute))
        (dolist (command (if (eq entry 'type1-direct)
                             '(self-insert-command kill-yank)
                           '(self-insert-command newline delete-backward-char kill-line
                             kill-word yank open-line undo kill-yank)))
          (let ((count (if (eq command 'self-insert-command) 500 200)))
            (condition-case err
                (let ((best (min (type1-sample mode entry command count)
                                 (type1-sample mode entry command count)
                                 (type1-sample mode entry command count))))
                  (princ (format "%s\t%s\t%s\t%d\t%.3f\n"
                                 mode entry command count (/ (* best 1e6) count))))
              (error
               (princ (format "%s\t%s\t%s\t%d\t%S\n"
                              mode entry command count err)))))))))
  (princ "TYPE1-TIMINGS-COMPLETE\n"))

(defun type1-profile ()
  (setq gc-cons-threshold most-positive-fixnum)
  (let ((gc-cons-threshold most-positive-fixnum))
    (type1-sample (intern (getenv "TYPE1_MODE"))
                  (intern (getenv "TYPE1_ENTRY"))
                  (intern (getenv "TYPE1_COMMAND"))
                  (string-to-number (getenv "TYPE1_N")) t)
    (princ "TYPE1-COMPLETE\n")))
