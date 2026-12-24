;;; par-fmt2-state.el --- Printer bindings and output streams -*- lexical-binding: t; -*-

(require 'cl-lib)

(defun par-fmt2-state-output (label thunk)
  (let ((output (funcall thunk)))
    (let ((print-escape-newlines t))
      (prin1 (cons label output))
      (terpri))))

(defun par-fmt2-state-render (object)
  (let ((symbols-with-pos-enabled t))
    (list (prin1-to-string object)
          (prin1-to-string object t)
          (format "%S" object)
          (format "%s" object))))

(par-fmt2-state-output
 '(default-escaping)
 (lambda ()
   (list (prin1-to-string "a\"b")
         (format "%S" "a\\b")
         (prin1-to-string (intern "a b"))
         (prin1-to-string (intern "+12"))
         (format "%S" (propertize "abc" 'face 'bold))
         (format "%S" '(alpha 'beta)))))

(dolist (case (list '(print-length 1 (alpha beta))
                    '(print-level 1 ((alpha)))
                    (let ((shared (list 'leaf)))
                      (list 'print-circle t (list shared shared)))
                    '(print-continuous-numbering t (alpha beta))
                    '(print-number-table [] alpha)
                    '(print-escape-control-characters t "a\001b")
                    '(print-escape-newlines t "a\nb")
                    '(print-escape-multibyte t "日")
                    (list 'print-escape-nonascii t (unibyte-string 233))
                    (list 'print-gensym t (make-symbol "alpha"))
                    '(print-quoted nil (quote alpha))
                    '(print-integers-as-characters t 268435456)
                    '(print-charset-text-property t "abc")
                    (let ((symbols-with-pos-enabled t))
                      (list 'print-symbols-bare t (position-symbol 'alpha 8)))
                    (list 'print-unreadable-function
                          (lambda (_object noescape)
                            (if noescape "unquoted marker" "quoted marker"))
                          (make-marker))
                    '(float-output-format "%.3f" 1.25)))
  (pcase-let ((`(,name ,value ,object) case))
    (par-fmt2-state-output
     (list name 'global)
     (lambda ()
       (let ((old (default-value name)))
         (unwind-protect
             (progn (set-default name value)
                    (par-fmt2-state-render object))
           (set-default name old)))))
    (par-fmt2-state-output
     (list name 'let)
     (lambda ()
       (cl-progv (list name) (list value)
         (par-fmt2-state-render object))))
    (par-fmt2-state-output
     (list name 'buffer-local)
     (lambda ()
       (with-temp-buffer
         (set (make-local-variable name) value)
         (par-fmt2-state-render object))))))

(par-fmt2-state-output
 '(streams)
 (lambda ()
   (let ((from-function nil))
     (prin1 '(alpha "b") (lambda (byte) (push byte from-function)))
     (list (apply #'string (nreverse from-function))
           (with-output-to-string (print 'alpha))
           (with-output-to-string (let ((standard-output standard-output))
                                    (princ "a")))
           (with-temp-buffer
             (let ((marker (copy-marker (point))))
               (prin1 '(alpha 1) (current-buffer))
               (princ 'prefix marker)
               (buffer-string)))))))

(par-fmt2-state-output
 '(message error overrides)
 (lambda ()
   (let ((inhibit-message t) (message-log-max nil))
     (list (message "<%S>" '(alpha 1))
           (error-message-string '(error "bad" (alpha 1)))
           (prin1-to-string '(alpha beta) nil '((length . 1)))))))

(par-fmt2-state-output
 '(plain-objects)
 (lambda ()
   (mapcar #'prin1-to-string
           (list "a\\b\"c" "a\"b" "a\\b" "a\001b" "日本"
                 (intern "a b") (intern "+12")
                 -17 1180591620717411303424 -1180591620717411303424 1.25 '(quote alpha)
                 '(a . b) [a 1] (record 'fmt2-demo 'alpha 2)
                 (make-hash-table) (make-byte-code 0 (unibyte-string 192 135)
                                                 [alpha] 1)))))

(par-fmt2-state-output
 '(buffer-marker)
 (lambda ()
   (let ((buffer (get-buffer-create " *par-fmt2-printer*")))
     (unwind-protect
         (with-current-buffer buffer
           (insert "abc")
           (list (prin1-to-string buffer)
                 (prin1-to-string (copy-marker 2))))
       (kill-buffer buffer)))))

(par-fmt2-state-output
 '(after-gc)
 (lambda ()
   (let ((before (prin1-to-string '(alpha "abc"))))
     (garbage-collect)
     (list before
           (prin1-to-string '(alpha "abc"))
           (let ((print-length 1))
             (format "%S" '(alpha "abc")))))))

(princ "standard-output-stream" t)
(terpri)
