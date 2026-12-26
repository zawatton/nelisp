;;; emacs-cc-thread-1.el --- thread.c primitives in Lisp -*- lexical-binding: t; -*-

;;; Commentary:

;; GNU's threads (src/thread.c): operating-system threads of which one at a
;; time, the holder of the global lock, runs Lisp.  A thread gives the lock
;; away only where GNU's does: in `thread-yield', `thread-join',
;; `mutex-lock', `condition-wait', and while it waits for input or time.
;;
;; `make-thread' starts a native thread with `thread-spawn'.  Each has its
;; own C stack, evaluator frames, root stack and catch chain, so a thread
;; can be suspended in the middle of any call, a dynamic module's included.
;; The global lock is a count per thread, its "cell": TURNS is the value the
;; thread waits for, and whoever passes the lock on adds one to the cell of
;; the next thread.  A waiting thread is in `nelisp-thread-join', which is a
;; safepoint: the collector finds and updates its roots there.  The
;; collector knows a native thread for ever, and waits for all it knows, so
;; a native thread whose function has returned does not end: it waits for
;; the next `make-thread', as a "worker".

;;; Code:

(declare-function nelisp-thread-join "ext:runtime")
(declare-function nelisp-thread-shared-alloc "ext:runtime")
(declare-function nelisp-thread-gc-inhibit "ext:runtime")
(declare-function nelisp-thread-atomic-add "ext:runtime")
(declare-function thread-spawn "ext:runtime")
(declare-function syscall-direct "ext:runtime")
(declare-function nelisp-module--thread-switched "emacs-cc-emacs-module-1")

(defvar emacs-cc-thread-1--current-thread nil "The thread that runs.")
(defvar emacs-cc-thread-1--main-thread nil)
(defvar main-thread)
(defvar emacs-cc-thread-1--threads nil "All live threads but the main one, newest first.")
(defvar emacs-cc-thread-1--runnable nil "Threads that wait only for their turn.")
(defvar emacs-cc-thread-1--last-error nil)
(defvar emacs-cc-thread-1--collect nil
  "Thread that asked the main thread for a garbage collection.")
(defvar emacs-cc-thread-1--pool nil
  "What belongs to this process, or nil.
A vector: process id, addresses of unused cells, idle workers as a list of
\(CELL . TURNS), and threads that have not run yet as an alist by cell.")

;; A thread is a record: type, name, buffer disposition, address of the
;; cell, turns, (FUNCTION . BUFFER), result, whether it is live, error symbol, error
;; data, the object it waits for, and non-nil if that wait can be ended by
;; `thread-signal'.
(defconst emacs-cc-thread-1--slots 12)

(defun emacs-cc-thread-1--object-p (object type)
  (and (recordp object) (eq (type-of object) type)))
(defun emacs-cc-thread-1--type-error (pred object)
  (signal 'wrong-type-argument (list pred object)))
(defun emacs-cc-thread-1--mutex-p (object)
  (or (and (fboundp 'mutexp) (mutexp object))
      (emacs-cc-thread-1--object-p object 'mutex)))
(defun emacs-cc-thread-1--condition-p (object)
  (or (and (fboundp 'condition-variable-p) (condition-variable-p object))
      (emacs-cc-thread-1--object-p object 'condition-variable)))
(defun emacs-cc-thread-1--thread-p (object)
  (or (and (fboundp 'threadp) (threadp object))
      (emacs-cc-thread-1--object-p object 'thread)))
(defun emacs-cc-thread-1--check-thread (object)
  (unless (emacs-cc-thread-1--thread-p object)
    (emacs-cc-thread-1--type-error 'threadp object)))

(defun emacs-cc-thread-1--make (name disposition function)
  "Return a new live thread object."
  (let ((thread (make-record 'thread (1- emacs-cc-thread-1--slots) nil)))
    (aset thread 1 name)
    (aset thread 2 disposition)
    (aset thread 4 0)
    (aset thread 5 function)
    (aset thread 7 t)
    thread))

(defun emacs-cc-thread-1--native-p ()
  "Return non-nil if this system can start native threads."
  (and (eq system-type 'gnu/linux) (string-prefix-p "x86_64" system-configuration)
       (fboundp 'thread-spawn) (fboundp 'nelisp-thread-join)))

(unless (fboundp 'current-thread)
  (defun current-thread () "Return the current thread."
    (or emacs-cc-thread-1--current-thread
        (setq emacs-cc-thread-1--main-thread
              (or emacs-cc-thread-1--main-thread
                  (emacs-cc-thread-1--make nil nil nil))
              main-thread emacs-cc-thread-1--main-thread
              emacs-cc-thread-1--current-thread emacs-cc-thread-1--main-thread))))
(unless (fboundp 'all-threads)
  (defun all-threads () "Return a list of all the live threads."
    (current-thread)
    (cons emacs-cc-thread-1--main-thread (reverse emacs-cc-thread-1--threads))))

;;;; The global lock

(defun emacs-cc-thread-1--pool ()
  "Return the pool of this process.  A saved image has another process's."
  (if (and emacs-cc-thread-1--pool
           (eq (aref emacs-cc-thread-1--pool 0) (emacs-pid)))
      emacs-cc-thread-1--pool
    (aset (current-thread) 3 nil)
    (aset (current-thread) 4 0)
    (setq emacs-cc-thread-1--runnable nil
          emacs-cc-thread-1--threads nil
          emacs-cc-thread-1--pool (vector (emacs-pid) nil nil nil))))

(defun emacs-cc-thread-1--cell ()
  "Return the address of a cell that is zero."
  (let ((pool (emacs-cc-thread-1--pool)))
    (unless (aref pool 1)
      (let ((page (nelisp-thread-shared-alloc 4096)) (cells nil))
        (dotimes (i 512) (push (+ page (* 8 i)) cells))
        (aset pool 1 cells)))
    (pop (aref pool 1))))

(defun emacs-cc-thread-1--resume (self)
  "Record that SELF is running."
  (setq emacs-cc-thread-1--current-thread self)
  (when (bound-and-true-p nelisp-module--state) (nelisp-module--thread-switched)))

(defun emacs-cc-thread-1--pass (self next)
  "Let NEXT run and wait until SELF, which is running, is on again."
  (let ((turns (1+ (aref self 4))))
    (aset self 4 turns)
    ;; The third argument is the cell to add one to, once SELF is waiting.
    (nelisp-thread-join (aref self 3) turns (aref next 3))
    (emacs-cc-thread-1--resume self)
    ;; The collector runs on the main thread only.
    (while (and emacs-cc-thread-1--collect (eq self emacs-cc-thread-1--main-thread))
      (let ((thread emacs-cc-thread-1--collect))
        (setq emacs-cc-thread-1--collect nil)
        (garbage-collect)
        (emacs-cc-thread-1--pass self thread)))))

(defun emacs-cc-thread-1--raise (self)
  "Signal the error that `thread-signal' left for SELF."
  (let ((symbol (aref self 8)) (data (aref self 9)))
    (when symbol
      (aset self 8 nil)
      (aset self 9 nil)
      (signal symbol data))))

(defun emacs-cc-thread-1--yield (self)
  "Let the other runnable threads run once."
  (when emacs-cc-thread-1--runnable
    (setq emacs-cc-thread-1--runnable
          (nconc emacs-cc-thread-1--runnable (list self)))
    (emacs-cc-thread-1--pass self (pop emacs-cc-thread-1--runnable))))

(defun emacs-cc-thread-1--block (self object)
  "Let SELF wait until another thread wakes it.  OBJECT is what it waits for."
  (aset self 10 object)
  (aset self 11 t)
  (unwind-protect
      (progn
        ;; Nobody can wake the only thread; GNU's sleeps forever, too.
        (while (null emacs-cc-thread-1--runnable) (syscall-direct 7 0 0 100 0 0 0))
        (let ((next (pop emacs-cc-thread-1--runnable)))
          (unless (eq next self) (emacs-cc-thread-1--pass self next))))
    (aset self 10 nil)
    (aset self 11 nil)))

(defun emacs-cc-thread-1--wake (object &optional one)
  "Make the threads that wait for OBJECT runnable, or only ONE of them."
  (current-thread)
  (let ((threads (append (nreverse (copy-sequence emacs-cc-thread-1--threads))
                         (list emacs-cc-thread-1--main-thread))))
    (while threads
      (let ((thread (pop threads)))
        (when (and (aref thread 11) (eq (aref thread 10) object))
          (emacs-cc-thread-1--wake-thread thread)
          (when one (setq threads nil)))))))

(defun emacs-cc-thread-1--wake-thread (thread)
  (aset thread 11 nil)
  (setq emacs-cc-thread-1--runnable
        (nconc emacs-cc-thread-1--runnable (list thread))))

(defun emacs-cc-thread-1--collect-garbage (original &rest arguments)
  "Around advice for `garbage-collect'."
  (let ((self (current-thread)))
    (if (eq self emacs-cc-thread-1--main-thread)
        (apply original arguments)
      (setq emacs-cc-thread-1--collect self)
      (emacs-cc-thread-1--pass self emacs-cc-thread-1--main-thread)
      (garbage-collect-heapsize))))

;;;; Threads

(defun emacs-cc-thread-1--run (thread)
  "Run THREAD's function and return the cell of the thread to go on with."
  (emacs-cc-thread-1--resume thread)
  (condition-case err
      (let ((buffer (cdr (aref thread 5))))
        (when (buffer-live-p buffer) (set-buffer buffer))
        (emacs-cc-thread-1--raise thread)
        (aset thread 6 (funcall (car (aref thread 5)))))
    (t (setq emacs-cc-thread-1--last-error err)))
  (aset thread 5 nil)
  (aset thread 7 nil)
  (setq emacs-cc-thread-1--threads (delq thread emacs-cc-thread-1--threads))
  (emacs-cc-thread-1--wake thread)
  (while (null emacs-cc-thread-1--runnable) (syscall-direct 7 0 0 100 0 0 0))
  (aref (pop emacs-cc-thread-1--runnable) 3))

(defun emacs-cc-thread-1--work (cell arrived)
  "Run one thread after another; a native thread's whole life."
  ;; A worker is its own kernel process, so it would outlive Emacs, waiting
  ;; for its turn: prctl(PR_SET_PDEATHSIG, SIGKILL) ends it with its parent.
  (syscall-direct 157 1 9 0 0 0 0)
  (nelisp-thread-join cell 1 arrived)
  (while t
    (let* ((pool emacs-cc-thread-1--pool)
           (job (assq cell (aref pool 3)))
           (thread (cdr job)))
      (aset pool 3 (delq job (aref pool 3)))
      (let ((next (emacs-cc-thread-1--run thread)) (turns (1+ (aref thread 4))))
        (setq job nil thread nil)
        (push (cons cell turns) (aref pool 2))
        (nelisp-thread-join cell turns next)))))

(defun emacs-cc-thread-1--start (thread)
  "Give THREAD a worker, which runs it when its turn comes."
  (let* ((pool (emacs-cc-thread-1--pool)) (idle (pop (aref pool 2))))
    (unless idle
      (let ((cell (emacs-cc-thread-1--cell)) (arrived (emacs-cc-thread-1--cell)))
        (condition-case nil
            (thread-spawn `(emacs-cc-thread-1--work ,cell ,arrived))
          (memory-full (error "Could not start a new thread")))
        ;; The new thread evaluates nothing while this one runs.
        (nelisp-thread-join arrived 1)
        (setq idle (cons cell 1))))
    (aset thread 3 (car idle))
    (aset thread 4 (cdr idle))
    (push (cons (car idle) thread) (aref pool 3))
    (push thread emacs-cc-thread-1--threads)
    (setq emacs-cc-thread-1--runnable
          (nconc emacs-cc-thread-1--runnable (list thread)))))

(unless (fboundp 'make-thread)
  (defun make-thread (function &optional name buffer-disposition)
    "Start a new thread and run FUNCTION in it.
When the function exits, the thread dies.  NAME, if given, must be a
string.  BUFFER-DISPOSITION determines how attached the thread is to its
current buffer."
    (when (and name (not (stringp name))) (emacs-cc-thread-1--type-error 'stringp name))
    (let ((self (current-thread))
          (thread (emacs-cc-thread-1--make name buffer-disposition
                                           (cons function (current-buffer)))))
      (if (emacs-cc-thread-1--native-p)
          (progn
            (emacs-cc-thread-1--pool)
            (unless (aref self 3) (aset self 3 (emacs-cc-thread-1--cell)))
            (unless (advice-member-p #'emacs-cc-thread-1--collect-garbage 'garbage-collect)
              (advice-add 'garbage-collect :around #'emacs-cc-thread-1--collect-garbage))
            (emacs-cc-thread-1--start thread))
        ;; Without native threads the function runs to its end right away.
        (condition-case err (aset thread 6 (funcall function))
          (error (setq emacs-cc-thread-1--last-error err)))
        (aset thread 5 nil)
        (aset thread 7 nil))
      thread)))

(unless (fboundp 'thread-join)
  (defun thread-join (thread)
    "Wait for THREAD to exit.
This blocks the current thread until THREAD exits or until the current
thread is signaled.  It returns the result of the THREAD function.  It
is an error for a thread to try to join itself."
    (emacs-cc-thread-1--check-thread thread)
    (let ((self (current-thread)) (symbol (aref thread 8)) (data (aref thread 9)))
      (when (eq thread self) (error "Cannot join current thread"))
      (while (and (aref thread 7) (null (aref self 8)))
        (emacs-cc-thread-1--block self thread))
      (emacs-cc-thread-1--raise self)
      (when symbol (signal symbol data))
      (aref thread 6))))
(unless (fboundp 'thread-yield)
  (defun thread-yield ()
    "Yield the CPU to another thread."
    (let ((self (current-thread)))
      (emacs-cc-thread-1--yield self)
      (emacs-cc-thread-1--raise self)
      nil)))
(unless (fboundp 'thread-signal)
  (defun thread-signal (thread error-symbol data)
    "Signal an error in a thread.
This acts like `signal', but arranges for the signal to be raised
in THREAD.  If THREAD is the current thread, acts just like `signal'.
This will interrupt a blocked call to `mutex-lock', `condition-wait',
or `thread-join' in the target thread.
If THREAD is the main thread, just the error message is shown."
    (emacs-cc-thread-1--check-thread thread)
    (cond
     ((eq thread (current-thread)) (signal error-symbol data))
     ((eq thread emacs-cc-thread-1--main-thread)
      (message "Error %s: %S" (current-thread) (cons error-symbol data)))
     ((aref thread 7)
      (aset thread 8 error-symbol)
      (aset thread 9 data)
      (when (aref thread 11) (emacs-cc-thread-1--wake-thread thread))))
    nil))
(unless (fboundp 'thread-last-error)
  (defun thread-last-error (&optional cleanup)
    "Return the last error form recorded by a dying thread.
If CLEANUP is non-nil, remove this error form from history."
    (prog1 emacs-cc-thread-1--last-error
      (when cleanup (setq emacs-cc-thread-1--last-error nil)))))
(unless (fboundp 'thread--blocker)
  (defun thread--blocker (thread) "Return the object that THREAD is blocking on."
    (emacs-cc-thread-1--check-thread thread)
    (aref thread 10)))
(unless (fboundp 'thread-buffer-disposition)
  (defun thread-buffer-disposition (thread) "Return the value of THREAD's buffer disposition."
    (emacs-cc-thread-1--check-thread thread)
    (aref thread 2)))

;;;; Mutexes and condition variables

;; A mutex is a record: type, name, and nil or (OWNER . COUNT).  A condition
;; variable is a record: type, mutex, name.

(unless (fboundp 'make-mutex)
  (defun make-mutex (&optional name) "Create a mutex."
    (when (and name (not (stringp name))) (emacs-cc-thread-1--type-error 'stringp name))
    (record 'mutex name nil)))
(unless (fboundp 'mutex-name)
  (defun mutex-name (&rest arguments)
  "Return the name of MUTEX. If no name was given when MUTEX was created, return nil."
  (unless (= (length arguments) 1)
    (signal 'wrong-number-of-arguments (list 'mutex-name (length arguments))))
  (let ((mutex (car arguments)))
    (unless (emacs-cc-thread-1--mutex-p mutex)
      (emacs-cc-thread-1--type-error 'mutexp mutex))
    (aref mutex 1))))

(defun emacs-cc-thread-1--lock (mutex self count)
  "Lock MUTEX for SELF, COUNT times, or once if COUNT is nil.
Only in that case an error from `thread-signal' ends the wait."
  (while (and (aref mutex 2) (or count (null (aref self 8))))
    (emacs-cc-thread-1--block self mutex))
  (unless (aref mutex 2)
    (aset mutex 2 (cons self (or count 1)))))

(defun emacs-cc-thread-1--unlock (mutex)
  "Release MUTEX and return how many times it was locked."
  (prog1 (cdr (aref mutex 2))
    (aset mutex 2 nil)
    (emacs-cc-thread-1--wake mutex)))

(unless (fboundp 'mutex-lock)
  (defun mutex-lock (mutex)
    "Acquire a mutex.
If the current thread already owns MUTEX, increment the count and
return.
Otherwise, if no thread owns MUTEX, make the current thread own it.
Otherwise, block until MUTEX is available, or until the current thread
is signaled using `thread-signal'."
    (unless (emacs-cc-thread-1--mutex-p mutex) (emacs-cc-thread-1--type-error 'mutexp mutex))
    (let ((state (aref mutex 2)) (self (current-thread)))
      (cond ((null state) (aset mutex 2 (cons self 1)))
            ((eq (car state) self) (setcdr state (1+ (cdr state))))
            (t (emacs-cc-thread-1--lock mutex self nil)
               (emacs-cc-thread-1--raise self)))
      nil)))
(unless (fboundp 'mutex-unlock)
  (defun mutex-unlock (mutex)
    "Release the mutex.
If this thread does not own MUTEX, signal an error.
Otherwise, decrement the mutex's count.  If the count is zero,
release MUTEX."
    (unless (emacs-cc-thread-1--mutex-p mutex) (emacs-cc-thread-1--type-error 'mutexp mutex))
    (let ((state (aref mutex 2)))
      (unless (and state (eq (car state) (current-thread)))
        (error "Cannot unlock mutex owned by another thread"))
      (if (> (cdr state) 1)
          (setcdr state (1- (cdr state)))
        (emacs-cc-thread-1--unlock mutex))
      nil)))

(unless (fboundp 'make-condition-variable)
  (defun make-condition-variable (mutex &optional name) "Make a condition variable associated with MUTEX."
    (unless (emacs-cc-thread-1--mutex-p mutex) (emacs-cc-thread-1--type-error 'mutexp mutex))
    (when (and name (not (stringp name))) (emacs-cc-thread-1--type-error 'stringp name))
    (record 'condition-variable mutex name)))
(unless (fboundp 'condition-mutex)
  (defun condition-mutex (&rest arguments)
  "Return the mutex associated with condition variable COND."
  (unless (= (length arguments) 1)
    (signal 'wrong-number-of-arguments
            (list 'condition-mutex (length arguments))))
  (let ((cond (car arguments)))
    (unless (emacs-cc-thread-1--condition-p cond)
      (emacs-cc-thread-1--type-error 'condition-variable-p cond))
    (aref cond 1))))
(unless (fboundp 'condition-name)
  (defun condition-name (&rest arguments)
  "Return the name of condition variable COND."
  (unless (= (length arguments) 1)
    (signal 'wrong-number-of-arguments
            (list 'condition-name (length arguments))))
  (let ((cond (car arguments)))
    (unless (emacs-cc-thread-1--condition-p cond)
      (emacs-cc-thread-1--type-error 'condition-variable-p cond))
    (aref cond 2))))

(defun emacs-cc-thread-1--held-mutex (cond)
  "Return the mutex of COND, which the current thread must hold."
  (unless (emacs-cc-thread-1--condition-p cond) (emacs-cc-thread-1--type-error 'condition-variable-p cond))
  (let* ((mutex (aref cond 1)) (state (aref mutex 2)))
    (unless (and state (eq (car state) (current-thread)))
      (error "Condition variable's mutex is not held by current thread"))
    mutex))

(unless (fboundp 'condition-wait)
  (defun condition-wait (cond)
    "Wait for the condition variable COND to be notified.
The mutex associated with COND must be held when this is called.
This releases the mutex and waits for COND to be notified or for
this thread to be signaled with `thread-signal'.  When
`condition-wait' returns, COND's mutex will again be locked by
this thread."
    (let* ((mutex (emacs-cc-thread-1--held-mutex cond)) (self (current-thread))
           (count (emacs-cc-thread-1--unlock mutex)))
      (unless (aref self 8) (emacs-cc-thread-1--block self cond))
      (emacs-cc-thread-1--lock mutex self count)
      (emacs-cc-thread-1--raise self)
      nil)))
(unless (fboundp 'condition-notify)
  (defun condition-notify (cond &optional all)
    "Notify COND, a condition variable.
This wakes a thread waiting on COND.
If ALL is non-nil, all waiting threads are awoken.
The mutex associated with COND must be held when this is called."
    ;; GNU releases the mutex and takes it again at once.  Nobody else can
    ;; run in between.
    (emacs-cc-thread-1--held-mutex cond)
    (emacs-cc-thread-1--wake cond (not all))
    nil))

(when (fboundp 'nelisp--repr) (current-thread))

(provide 'emacs-cc-thread-1)
;;; emacs-cc-thread-1.el ends here
