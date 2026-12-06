;;; par-process-wait.el --- Process and timer wakeup ordering -*- lexical-binding: t; -*-

(require 'timer)
(defvar par-wait-native (fboundp 'nelisp-process-start-process))
(when par-wait-native
  (add-to-list 'load-path (expand-file-name "packages/emacs-lib-core/src" default-directory))
  (require 'emacs-time)
  (require 'emacs-command-loop)
  (require 'emacs-process)
  (setq emacs-standalone-force-mode t)
  (unless (fboundp 'sleep-for)
    (defalias 'sleep-for #'nelisp-async-core--nanosleep)))

(defun par-wait-spawn (command filter sentinel)
  (if par-wait-native
      (let ((process (apply #'nelisp-process-start-process command)))
        (emacs-process--native-set-metadata process :name "par-wait")
        (emacs-process--native-set-metadata process :filter filter)
        (emacs-process--native-set-metadata process :sentinel sentinel)
        process)
    (make-process :name "par-wait" :command command :connection-type 'pipe
                  :filter filter :sentinel sentinel)))

(defun par-wait-output (process seconds &optional one)
  (if par-wait-native
      (emacs-process-accept-process-output process seconds nil one)
    (accept-process-output process seconds nil one)))

(defun par-wait-delete (process)
  (if par-wait-native
      (emacs-process-delete-process process)
    (delete-process process)))

(defun par-wait-print (value)
  (prin1 value)
  (terpri))

(let ((events nil) (readable nil) (finished nil)
      (limit (+ (float-time) 2))
      process)
  (setq process
        (par-wait-spawn
         '("/bin/sh" "-c" "printf ready; sleep 0.04; printf final")
         (lambda (_ text) (push text events))
         (lambda (_ text) (setq finished t) (push text events))))
  (unwind-protect
      (progn
        (while (and (not finished) (< (float-time) limit))
          (setq readable (or (par-wait-output process 0.05) readable)))
        (par-wait-print (list 'output readable
                              (apply #'concat (nreverse events)))))
    (par-wait-delete process)))

;; The parent exits while its descendant still holds the output pipe open.
;; This requires a child status wakeup rather than pipe EOF.
(let* ((finished nil)
       (process (par-wait-spawn
                 '("/bin/sh" "-c" "sleep 0.06; sleep 0.60 & exit 0")
                 #'ignore (lambda (_ text) (setq finished text))))
       (start (float-time)))
  (unwind-protect
      (progn
        (par-wait-output process 0.50)
        (par-wait-print (list 'child-exit finished (< (- (float-time) start) 0.35))))
    (par-wait-delete process)))

(let* ((fired nil) (finished nil)
      (limit (+ (float-time) 2))
      (process (par-wait-spawn
                '("/bin/sleep" "0.35") #'ignore
                (lambda (&rest _) (setq finished t)))))
  (unwind-protect
      (let ((deadline (+ (float-time) 0.01)))
        (run-at-time 0.01 nil (lambda () (setq fired (float-time))))
        (while (and (not finished) (< (float-time) limit))
          (par-wait-output process 0.23))
        (par-wait-print (list 'timer (and fired (< (- fired deadline) 0.15))
                              finished)))
    (par-wait-delete process)))

(let* ((seen nil) (limit (+ (float-time) 2))
      (slow (par-wait-spawn '("/bin/sleep" "0.12") #'ignore
                             (lambda (&rest _) (push 'slow seen))))
      (fast (par-wait-spawn '("/bin/sleep" "0.01") #'ignore
                             (lambda (&rest _) (push 'fast seen)))))
  (unwind-protect
      (progn
        (while (and (not (memq 'fast seen)) (< (float-time) limit))
          (par-wait-output fast 0.05 t))
        (par-wait-print (list 'only (reverse seen)))
        (while (and (not (memq 'slow seen)) (< (float-time) limit))
          (par-wait-output nil 0.05))
        (par-wait-print (list 'both (nreverse seen))))
    (par-wait-delete fast)
    (par-wait-delete slow)))

(let ((process (par-wait-spawn '("/bin/sleep" "0.2") #'ignore #'ignore)))
  (unwind-protect
      (par-wait-print (list 'no-output (par-wait-output process 0.001)))
    (par-wait-delete process)))

(let ((process (par-wait-spawn '("/bin/sleep" "0.2") #'ignore #'ignore)))
  (unwind-protect
      (par-wait-print
       (list 'timeout
             (with-timeout (0.01 'expired)
               (par-wait-output process 0.004)
               (par-wait-output process 0.10)
               'missed)))
    (par-wait-delete process)))

(par-wait-print
 (list 'input
       (if par-wait-native
           (progn
             (emacs-command-loop-feed-events ?z)
             (prog1 (emacs-command-loop-sit-for 0.05)
               (emacs-command-loop--read-event-raw)))
         (let ((unread-command-events '(?z)) (noninteractive nil))
           (sit-for 0.05 t)))))

;; Feed input from a real pipe while the wait is blocked in the OS.
(par-wait-print
 (list 'input-fd
       (if par-wait-native
           (let* ((process
                   (nelisp-process-start-process "/bin/sh" "-c"
                                                "sleep 0.02; printf z"))
                  (emacs-command-loop-input-file-descriptor
                   (list (aref process 2)))
                  (emacs-command-loop-input-pending-function nil)
                  (emacs-command-loop-input-poll-function
                   (lambda (_)
                     (when (= 1 (aref (nelisp-process-poll process) 0))
                       (let ((text (nelisp-process-read-output process 1)))
                         (and text (aref text 0))))))
                  (emacs-process--wait-poll-and-signal-storage nil)
                  (delay (symbol-function 'emacs-command-loop--delay)))
             (unwind-protect
                 (progn
                   (fset 'emacs-command-loop--delay
                         (lambda (_) (error "Input wait did not poll the fd")))
                   (and (not (emacs-command-loop-sit-for 1 t))
                        (eq ?z (emacs-command-loop--read-event-raw))
                        (and emacs-process--wait-poll-and-signal-storage t)))
               (fset 'emacs-command-loop--delay delay)
               (nelisp-process-delete process)))
         (let ((unread-command-events nil) (noninteractive nil))
           (let ((process (make-process
                           :name "par-wait-input" :connection-type 'pipe
                           :command '("/bin/sh" "-c" "sleep 0.02; printf z")
                           :filter (lambda (_ text)
                                     (push (aref text 0) unread-command-events))
                           :sentinel #'ignore)))
             (unwind-protect
                 (and (accept-process-output process 1)
                      (eq ?z (car unread-command-events))
                      (not (sit-for 1 t)))
               (delete-process process)))))))
