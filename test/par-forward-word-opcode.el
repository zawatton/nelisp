;;; par-forward-word-opcode.el --- word motion from byte code -*- lexical-binding: t; -*-

(require 'bytecomp)

(defvar par-fwo-step
  (byte-compile '(lambda (n) (list (forward-word n) (point)))))

(defun par-fwo-walk (name)
  "Print what the opcode and the function do from every position."
  (let ((same t) (log nil))
    (dolist (arg '(nil 1 -1 2 -3 50 0))
      (let ((p (point-min)))
        (while (<= p (point-max))
          (goto-char p)
          (let ((a (funcall par-fwo-step arg)) b)
            (goto-char p)
            (setq b (let ((v (apply #'forward-word (list arg)))) (list v (point))))
            (unless (equal a b) (setq same (list p arg a b)))
            (when (zerop (% p 7)) (push (cons arg a) log)))
          (setq p (1+ p)))))
    (princ (format "%s same=%S %S\n" name same (nreverse log)))))

;; Any property anywhere used to send later calls to the slow scan.
(with-temp-buffer (insert (propertize "x" 'face 'bold)))
(with-temp-buffer
  (insert "foo bar_baz  qux.\n\n  one-two 3x")
  (par-fwo-walk "plain")
  (narrow-to-region 5 20)
  (par-fwo-walk "narrowed")
  (widen)
  (modify-syntax-entry ?_ "w" (let ((table (make-syntax-table)))
                                (set-syntax-table table) table))
  (par-fwo-walk "syntax"))
(with-temp-buffer
  (insert "foo " (propertize "field" 'field 'a) " bar")
  (par-fwo-walk "field"))
(with-temp-buffer
  (insert "foo bar baz")
  (put-text-property 5 6 'syntax-table '(1))
  (setq-local parse-sexp-lookup-properties t)
  (par-fwo-walk "syntax-property"))
(with-temp-buffer
  (insert "foo bar baz")
  (overlay-put (make-overlay 5 7) 'field 'o)
  (par-fwo-walk "overlay"))
(with-temp-buffer
  (insert "日本語 text ひらがなカタカナ end")
  (par-fwo-walk "multibyte"))
(defun par-fwo-boundary (pos _limit) (1+ pos))
(with-temp-buffer
  (insert "fooBar bazQux")
  (let ((find-word-boundary-function-table (make-char-table nil)))
    (set-char-table-range find-word-boundary-function-table t
                          #'par-fwo-boundary)
    (par-fwo-walk "boundary")))
(princ (format "%S\n" (condition-case e (with-temp-buffer (funcall par-fwo-step 'a))
                        (error e))))
