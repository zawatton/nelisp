;;; w32-socket-reap-repro.el --- Plain-Emacs repro for nelisp issue #14 -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Diagnostic only.  Issue #14: on Windows GNU Emacs 31.1 a freshly
;; accepted loopback connection breaks ("connection broken by remote
;; peer" on both ends) at the same millisecond another process object
;; is reaped or deleted, and the listening socket then accepts nothing
;; more.  This file tries to reproduce that with nothing but
;; `make-network-process' and `make-process', without the nelisp-service
;; package.
;;
;; Each round creates a listening server, then a "victim" whose death
;; overlaps a live ping/pong exchange on a fresh "target" connection:
;;
;;   child   a short-lived child process exits (the `auto' daemon case)
;;   linger  a rejected connection is deleted by a 0.3 s linger timer
;;           after its peer already closed (the reject-linger case)
;;   probe   a connect-then-delete port probe (the port-in-use case)
;;   all     every victim above in the same round
;;   none    no victim (control)
;;   selftest  delete the server and its connections mid-ping; must be
;;           reported as an anomaly with listener-dead (negative control)
;;
;; A round is an anomaly when the target sees any sentinel event, misses
;; a reply for 2 s, or when the server then fails to accept a new
;; connection within 2 s (listener-dead).
;;
;; Usage:
;;   REPRO_MODE=all REPRO_ROUNDS=200 emacs --batch -Q \
;;     -l tools/w32-socket-reap-repro.el -f w32-repro-main
;; Exit status is 1 when any round was anomalous.

;;; Code:

(defvar w32-repro--t0 (float-time))
(defvar w32-repro--events nil "Newest-first (TIME . TEXT) for the round.")

(defun w32-repro--log (fmt &rest args)
  "Record an event built from FMT and ARGS."
  (push (cons (- (float-time) w32-repro--t0) (apply #'format fmt args))
        w32-repro--events))

(defun w32-repro--wait (pred timeout)
  "Spin the event loop until PRED is non-nil or TIMEOUT seconds pass."
  (let ((deadline (+ (float-time) timeout)))
    (while (and (not (funcall pred)) (< (float-time) deadline))
      (accept-process-output nil 0.005))
    (funcall pred)))

(defun w32-repro--line-filter (handler)
  "Return a process filter calling HANDLER with each complete line."
  (let ((pending ""))
    (lambda (proc chunk)
      (setq pending (concat pending chunk))
      (while (string-match "\n" pending)
        (let ((line (substring pending 0 (match-beginning 0))))
          (setq pending (substring pending (match-end 0)))
          (funcall handler proc line))))))

;;; Server ----------------------------------------------------------------

(defvar w32-repro--reject-next nil
  "Non-nil makes the server reject the next accepted connection.")
(defvar w32-repro--accepted 0)

(defun w32-repro--server-start ()
  "Start a loopback server on a free port and return it."
  (make-network-process
   :name "repro-server" :server t :host "127.0.0.1" :service t
   :family 'ipv4 :noquery t :coding 'utf-8
   :log (lambda (_server conn _msg)
          (setq w32-repro--accepted (1+ w32-repro--accepted))
          (process-put conn 'w32-repro-server t)
          (if (not w32-repro--reject-next)
              (progn (w32-repro--log "srv accept %s -> WELCOME" conn)
                     (process-send-string conn "WELCOME\n"))
            (setq w32-repro--reject-next nil)
            (w32-repro--log "srv accept %s -> REJECT" conn)
            (process-send-string conn "REJECT\n")
            ;; Same shape as nelisp-service-daemon--reject.
            (run-at-time 0.3 nil
                         (lambda ()
                           (w32-repro--log "srv linger delete %s" conn)
                           (condition-case nil (delete-process conn)
                             (error nil))))))
   :filter (w32-repro--line-filter
            (lambda (conn line)
              (when (equal line "PING")
                (process-send-string conn "PONG\n"))))
   :sentinel (lambda (conn event)
               (w32-repro--log "srv sentinel %s: %s" conn
                               (string-trim event)))))

(defun w32-repro--connect (name filter)
  "Open a client connection NAME to the current server with FILTER."
  (make-network-process
   :name name :host "127.0.0.1" :service w32-repro--port
   :family 'ipv4 :noquery t :coding 'utf-8 :filter filter
   :sentinel (lambda (p event)
               (w32-repro--log "cli sentinel %s: %s" p (string-trim event))
               (when (string-prefix-p "target" (process-name p))
                 (setq w32-repro--target-broken (string-trim event))))))

(defvar w32-repro--port nil)
(defvar w32-repro--target-broken nil)

;;; Victims ---------------------------------------------------------------

(defun w32-repro--victim-child ()
  "Start a child process that exits after a short random delay."
  (let ((emacs (expand-file-name invocation-name invocation-directory)))
    (make-process
     :name "victim-child" :connection-type 'pipe :noquery t
     :command (list emacs "--batch" "-Q" "--eval"
                    (format "(sleep-for %.3f)" (/ (random 300) 1000.0)))
     :filter #'ignore
     :sentinel (lambda (p event)
                 (w32-repro--log "child sentinel %s: %s" p
                                 (string-trim event))))))

(defun w32-repro--victim-linger ()
  "Open a connection the server rejects and deletes after a linger."
  (setq w32-repro--reject-next t)
  (w32-repro--connect
   "victim-linger"
   (w32-repro--line-filter
    (lambda (p line)
      (w32-repro--log "cli victim got %s; delete" line)
      (delete-process p)))))

(defun w32-repro--victim-probe ()
  "Connect and immediately delete, like a port-in-use probe."
  (let ((p (condition-case nil
               (w32-repro--connect "victim-probe" #'ignore)
             (error nil))))
    (when p
      (w32-repro--log "probe delete %s" p)
      (delete-process p))))

;;; Rounds ----------------------------------------------------------------

(defun w32-repro--ping-target (target duration)
  "Ping TARGET every 20 ms for DURATION seconds.
Return nil on success, else a string describing the failure."
  (let ((deadline (+ (float-time) duration))
        (failure nil))
    (while (and (not failure) (< (float-time) deadline))
      (let ((before (get 'w32-repro 'pongs)))
        (condition-case err
            (process-send-string target "PING\n")
          (error (setq failure (format "send: %S" err))))
        (unless failure
          (unless (w32-repro--wait
                   (lambda () (or w32-repro--target-broken
                                  (/= before (get 'w32-repro 'pongs))))
                   2)
            (setq failure "no PONG within 2 s"))
          (when w32-repro--target-broken
            (setq failure (format "target sentinel: %s"
                                  w32-repro--target-broken)))
          (unless failure
            (accept-process-output nil 0.02)))))
    failure))

(defun w32-repro--round (mode)
  "Run one round in MODE; return nil or a failure description."
  (setq w32-repro--events nil w32-repro--target-broken nil
        w32-repro--reject-next nil w32-repro--accepted 0)
  (put 'w32-repro 'pongs 0)
  (let* ((server (w32-repro--server-start))
         (_ (process-put server 'w32-repro-server t))
         (w32-repro--port (process-contact server :service))
         (victims (if (eq mode 'all) '(child linger probe) (list mode)))
         (welcomed nil) target failure)
    (unwind-protect
        (progn
          (when (memq 'child victims) (w32-repro--victim-child))
          (when (memq 'linger victims) (w32-repro--victim-linger))
          ;; Land the target's handshake near the victims' deaths.
          (accept-process-output nil (/ (random 350) 1000.0))
          (setq target
                (w32-repro--connect
                 "target"
                 (w32-repro--line-filter
                  (lambda (_p line)
                    (cond ((equal line "WELCOME") (setq welcomed t))
                          ((equal line "PONG")
                           (put 'w32-repro 'pongs
                                (1+ (get 'w32-repro 'pongs)))))))))
          (when (memq 'probe victims) (w32-repro--victim-probe))
          (when (memq 'selftest victims)
            (run-at-time 0.2 nil
                         (lambda ()
                           (dolist (p (process-list))
                             (when (eq (process-get p 'w32-repro-server)
                                       t)
                               (delete-process p))))))
          (unless (w32-repro--wait (lambda () (or welcomed
                                                  w32-repro--target-broken))
                                   10)
            (setq failure "no WELCOME within 10 s"))
          (when (and (not failure) w32-repro--target-broken)
            (setq failure (format "target sentinel before WELCOME: %s"
                                  w32-repro--target-broken)))
          (unless failure
            (setq failure (w32-repro--ping-target target 0.8)))
          (when failure
            ;; Does the listener still accept?
            (let ((before w32-repro--accepted)
                  (p (condition-case nil
                         (w32-repro--connect "after" #'ignore)
                       (error nil))))
              (unless (w32-repro--wait
                       (lambda () (> w32-repro--accepted before)) 2)
                (setq failure (concat failure "; listener-dead")))
              (when p (delete-process p))))
          failure)
      (when (process-live-p target) (delete-process target))
      ;; Let lingering timers and children finish inside this round.
      (w32-repro--wait (lambda () (null (seq-filter
                                         (lambda (p)
                                           (string-prefix-p
                                            "victim" (process-name p)))
                                         (process-list))))
                       3)
      (accept-process-output nil 0.35)
      (delete-process server))))

(defun w32-repro-main ()
  "Run REPRO_ROUNDS rounds in REPRO_MODE and exit 1 on any anomaly."
  (let* ((mode (intern (or (getenv "REPRO_MODE") "all")))
         (rounds (string-to-number (or (getenv "REPRO_ROUNDS") "50")))
         (bad 0) (dead 0))
    (random t)
    (dotimes (i rounds)
      (let ((failure (w32-repro--round mode)))
        (when failure
          (setq bad (1+ bad))
          (when (string-suffix-p "listener-dead" failure)
            (setq dead (1+ dead)))
          (princ (format "ANOMALY round=%d mode=%s: %s\n" i mode failure))
          (dolist (e (reverse w32-repro--events))
            (princ (format "  %9.3f %s\n" (car e) (cdr e)))))))
    (princ (format "REPRO mode=%s rounds=%d anomalies=%d listener_dead=%d\n"
                   mode rounds bad dead))
    (kill-emacs (if (> bad 0) 1 0))))

(provide 'w32-socket-reap-repro)
;;; w32-socket-reap-repro.el ends here
