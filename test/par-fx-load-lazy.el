;;; par-fx-load-lazy.el --- Results across FX load-time admission -*- lexical-binding: t; -*-

(defvar load-in-progress)

(defun par-fx-load-lazy-helper (value)
  (if (integerp value)
      (1+ value)
    (let ((frames (backtrace-frames)))
      (signal 'wrong-type-argument
              (list 'integerp value
                    (and (memq 'par-fx-load-lazy-helper (mapcar #'cadr frames)) t))))))

(defun par-fx-load-lazy-error ()
  (condition-case err
      (par-fx-load-lazy-helper "bad")
    (wrong-type-argument err)))

(let ((load-in-progress t))
  (prin1 (par-fx-load-lazy-helper 9))
  (terpri)
  (prin1 (par-fx-load-lazy-error))
  (terpri)
  (dotimes (index 40)
    (unless (= (par-fx-load-lazy-helper index) (1+ index))
      (error "Wrong result at call %d" index))))
(prin1 (par-fx-load-lazy-helper 9))
(terpri)
(prin1 (par-fx-load-lazy-error))
(terpri)
