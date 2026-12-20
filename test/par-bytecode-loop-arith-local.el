;;; par-bytecode-loop-arith-local.el --- hot byte-code loops: arithmetic, list mutation, buffer-local variables -*- lexical-binding: t; -*-

;; Every operation runs 300 times inside one compiled function, so the fast
;; bytecode loop (when present) takes over the activation.  Errors are caught
;; inside the loop and reported by condition and data only.

(defvar par-bl-v 10)
(defvar par-bl-w 20)
(defvar-local par-bl-loc 1)

(defun par-bl--arith ()
  (byte-compile
   '(lambda (a b)
      (let (r)
        (dotimes (_ 300)
          (setq r (list (condition-case e (/ a b) (error (list 'E (car e) (cdr e))))
                        (condition-case e (% a b) (error (list 'E (car e) (cdr e))))
                        (condition-case e (- a) (error (list 'E (car e) (cdr e))))
                        (condition-case e (max a b) (error (list 'E (car e) (cdr e))))
                        (condition-case e (min a b) (error (list 'E (car e) (cdr e)))))))
        r))))

(let ((f (par-bl--arith))
      (big (expt 2 70)))
  (prin1
   (list :arith
         (mapcar (lambda (p) (funcall f (car p) (cdr p)))
                 (list (cons 7 2) (cons -7 2) (cons 7 -2) (cons -7 -2) (cons 0 5)
                       (cons 5 0) (cons 0 0) (cons most-negative-fixnum -1)
                       (cons most-positive-fixnum 1) (cons most-negative-fixnum 1)
                       (cons 1.5 2) (cons 7 2.0) (cons 7 'a) (cons 'a 7)
                       (cons big 3) (cons (- big) 3) (cons 3 big)
                       (cons (with-temp-buffer (insert "abcdef") (copy-marker 5)) 2)
                       (cons 9 (with-temp-buffer (insert "abcdef") (copy-marker 4)))))))
  (terpri))

;; A redefined `/' function cell: byte code (Bquo) does not consult it.
(let ((f (byte-compile '(lambda (a b) (let (r) (dotimes (_ 300) (setq r (/ a b))) r))))
      (orig (symbol-function '/)))
  (unwind-protect
      (progn
        (fset '/ (lambda (&rest _) 'redefined))
        (prin1 (list :redef (funcall f 12 4))))
    (fset '/ orig))
  (prin1 (list :restored (funcall f 12 4)))
  (terpri))

(defun par-bl--nrev ()
  (byte-compile
   '(lambda (mk)
      (let (r)
        (dotimes (_ 300)
          (setq r (condition-case e (nreverse (funcall mk)) (error (car e)))))
        r))))

(defun par-bl--nconc ()
  (byte-compile
   '(lambda (mk1 mk2)
      (let (r)
        (dotimes (_ 300)
          (setq r (condition-case e (nconc (funcall mk1) (funcall mk2)) (error (car e)))))
        r))))

(defun par-bl--circ (n)
  (let ((l (make-list n 1)))
    (setcdr (last l) l)
    l))

(let ((nrev (par-bl--nrev)) (ncon (par-bl--nconc)))
  (prin1
   (list :nreverse
         (funcall nrev (lambda () nil))
         (funcall nrev (lambda () (list 1)))
         (funcall nrev (lambda () (list 1 2 3 4)))
         (funcall nrev (lambda () (cons 1 2)))
         (funcall nrev (lambda () (cons 1 (cons 2 3))))
         (funcall nrev (lambda () (par-bl--circ 3)))
         (funcall nrev (lambda () (vector 1 2 3)))
         (funcall nrev (lambda () 5))
         (funcall nrev (lambda () (make-list 5000 'x))))
   )
  (terpri)
  (prin1
   (list :nconc
         (funcall ncon (lambda () nil) (lambda () (list 1)))
         (funcall ncon (lambda () (list 1 2)) (lambda () (list 3)))
         (funcall ncon (lambda () (list 1 2)) (lambda () 3))
         (funcall ncon (lambda () (list 1 2)) (lambda () nil))
         (funcall ncon (lambda () nil) (lambda () nil))
         (funcall ncon (lambda () (cons 1 2)) (lambda () (list 3)))
         (funcall ncon (lambda () 'a) (lambda () (list 3)))
         (funcall ncon (lambda () (par-bl--circ 3)) (lambda () (list 3)))
         (length (funcall ncon (lambda () (make-list 5000 'x)) (lambda () (list 3)))))
   )
  (terpri))

;; Buffer-local variables read, set and let-bound in hot loops.
(let ((rd (byte-compile '(lambda (n) (let ((s 0)) (dotimes (_ n) (setq s (+ s par-bl-v))) s))))
      (rl (byte-compile '(lambda (n) (let ((s 0)) (dotimes (_ n) (setq s (+ s par-bl-loc))) s))))
      (wr (byte-compile '(lambda (n) (dotimes (i n) (setq par-bl-v (1+ i))) par-bl-v)))
      (wl (byte-compile '(lambda (n) (dotimes (i n) (setq par-bl-loc (+ 100 i))) par-bl-loc)))
      (wrw (byte-compile '(lambda (n) (dotimes (i n) (setq par-bl-w i)) par-bl-w)))
      (res nil))
  (push (list :global (funcall rd 300) (funcall rl 300)) res)
  (with-temp-buffer
    (setq-local par-bl-loc 3)
    (make-local-variable 'par-bl-v)
    (setq par-bl-v 5)
    (push (list :local-read (funcall rd 300) (funcall rl 300)) res)
    (with-temp-buffer
      (push (list :other-buffer (funcall rd 300) (funcall rl 300)
                  (local-variable-p 'par-bl-v) (local-variable-p 'par-bl-loc)) res))
    (push (list :local-set (funcall wr 300) (funcall wl 300)
                (default-value 'par-bl-v) (default-value 'par-bl-loc)) res)
    (push (list :let-local
                (let ((par-bl-v 7) (par-bl-loc 9)) (list (funcall rd 300) (funcall rl 300)))
                (funcall rd 300) (funcall rl 300)) res)
    (push (list :let-set
                (let ((par-bl-v 7)) (funcall wr 300) par-bl-v)
                par-bl-v (default-value 'par-bl-v)) res)
    (kill-local-variable 'par-bl-v)
    (kill-local-variable 'par-bl-loc)
    (push (list :killed (funcall rd 300) (funcall rl 300)
                (local-variable-p 'par-bl-v) (local-variable-p 'par-bl-loc)) res))
  (with-temp-buffer
    (push (list :let-global
                (let ((par-bl-v 7)) (funcall rd 300))
                (let ((par-bl-v 7)) (funcall wr 300) par-bl-v)
                par-bl-v (funcall rd 3)) res)
    (push (list :auto-local (funcall wl 300) (local-variable-p 'par-bl-loc)
                (default-value 'par-bl-loc)) res))
  ;; A variable watcher sees every set from the loop.
  (let ((log nil))
    (add-variable-watcher 'par-bl-w
                          (lambda (sym new op where)
                            (push (list sym new op (bufferp where)) log)))
    (funcall wrw 3)
    (with-temp-buffer
      (make-local-variable 'par-bl-w)
      (funcall wrw 3))
    (remove-variable-watcher 'par-bl-w (car (get-variable-watchers 'par-bl-w)))
    (funcall wrw 3)
    (push (list :watcher (reverse log) par-bl-w) res))
  (prin1 (nreverse res))
  (terpri))
