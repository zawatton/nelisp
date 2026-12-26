;;; par-langs2-jsonrpc.el --- jsonrpc against a fake server on a pipe -*- lexical-binding: t; -*-
(load (expand-file-name "par-langs2-common" (file-name-directory load-file-name)) nil t)

(require 'jsonrpc)

(defvar pl2-events nil)

(defun pl2-connect ()
  (make-instance
   'jsonrpc-process-connection
   :name "fake"
   :request-dispatcher (lambda (_conn method params)
                         (push (list 'request method params) pl2-events)
                         (list :a 1 :b []))
   :notification-dispatcher (lambda (_conn method params)
                              (push (list 'notification method params) pl2-events))
   :on-shutdown (lambda (_conn) (push 'shutdown pl2-events))
   :process (lambda ()
              (make-process :name "fake"
                            :command (list "python3"
                                           (expand-file-name "fake-lsp.py" pl2-dir))
                            :connection-type 'pipe
                            :coding 'utf-8-emacs-unix
                            :noquery t
                            :stderr (get-buffer-create "*fake stderr*")))))

(defun pl2-wait (pred)
  (let ((end (+ (float-time) 10)))
    (while (and (not (funcall pred)) (< (float-time) end))
      (accept-process-output nil 0.05))
    (funcall pred)))

(let ((inhibit-message t)
      (conn (pl2-connect)))
  (pl2-say "running %S" (and (jsonrpc-running-p conn) t))
  (pl2-try "echo"
    (pl2-say "echo %S" (jsonrpc-request conn :test/echo
                                        (list :s "a\"b\n☃" :n 3 :f 1.5 :t t
                                              :no :json-false :nil nil
                                              :v [1 [2] []] :o (make-hash-table)))))
  (pl2-try "large"
    (let ((big (make-string 300000 ?x)))
      (pl2-say "large %S" (equal (plist-get (jsonrpc-request conn :test/echo (list :big big))
                                            :big)
                                 big))))
  (pl2-try "fail"
    (jsonrpc-request conn :test/fail nil))
  (pl2-try "async"
    (let (ok err)
      (jsonrpc-async-request conn :test/echo (list :k 1)
                             :success-fn (lambda (r) (setq ok r)))
      (jsonrpc-async-request conn :test/fail nil
                             :error-fn (lambda (e) (setq err e)))
      (pl2-wait (lambda () (and ok err)))
      (pl2-say "async %S %S" ok err)))
  (pl2-try "timeout"
    (let (timed)
      (jsonrpc-async-request conn :test/never nil :timeout 0.3
                             :timeout-fn (lambda () (setq timed t)))
      (pl2-wait (lambda () timed))
      (pl2-say "timeout %S" timed))
    (pl2-say "%S" (jsonrpc-request conn :test/never nil :timeout 0.3)))
  (pl2-try "incoming"
    (jsonrpc-notify conn :test/note (list :x 1))
    (jsonrpc-request conn :test/notifyMe nil)
    (pl2-wait (lambda () (>= (length pl2-events) 2)))
    (pl2-say "events %S" (reverse pl2-events))
    (pl2-say "seen %S" (jsonrpc-request conn :test/seen nil)))
  (pl2-try "shutdown"
    (jsonrpc-notify conn :exit nil)
    (pl2-wait (lambda () (not (jsonrpc-running-p conn))))
    (jsonrpc-shutdown conn t)
    (pl2-say "running %S %S" (jsonrpc-running-p conn) (car pl2-events))))
