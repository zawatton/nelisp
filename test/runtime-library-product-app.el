;;; Runtime library application used by the C acceptance host.
(defvar lib2-value)
(defun lib2-add (a b) (+ a b))
(defun lib2-echo (value) value)
(defun lib2-fault () (error "expected"))
(defun lib2-throw () (throw 'nowhere 88))
(defun lib2-collect () (garbage-collect) 42)
(defun lib2-exit () (kill-emacs 0))
(defun lib2-log () (princ "hello") 9)
(defun lib2-get () lib2-value)
(defun lib2-set (value) (setq lib2-value value))
;; Resources which the runtime must release, object handles, memory failure.
;; The timer descriptor, the duplicate and the child stay open on purpose.
(defvar lib3-keep nil)
(defun lib3-open ()
  (setq lib3-keep
        (list (nelisp-socket-listen "127.0.0.1" 0)
              (syscall-direct 291 0 0 0 0 0 0)     ; epoll_create1
              (syscall-direct 283 1 0 0 0 0 0)     ; timerfd_create
              (syscall-direct 32 2 0 0 0 0 0)      ; dup
              (make-process :name "lib3" :command '("/bin/sleep" "100"))
              (run-at-time 100 nil #'ignore)))
  (call-process "/bin/true")
  1)
(defun lib3-dup () (syscall-direct 32 2 0 0 0 0 0))
(defun lib3-close (fd) (syscall-direct 3 fd 0 0 0 0 0))
(defun lib3-list () (list 1 2 3))
(defun lib3-sum (list) (apply #'+ list))
(defun lib3-eat ()
  (let (keep)
    (while t (setq keep (cons (make-string 65536 ?a) keep)))))
;; Windows: a socket and a child process with its pipes, left open.
(defun lib3-open-windows (program)
  (setq lib3-keep
        (list (nelisp-socket-listen "127.0.0.1" 0)
              (make-process :name "lib3" :command (list program "--sleep"))))
  1)
