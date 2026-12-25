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

;; A buffer-local value is invisible to string results, but a stream uses the
;; value of the buffer it prints in.
(par-fmt2-state-output
 '(buffer-local-streams)
 (lambda ()
   (with-temp-buffer
     (setq-local print-length 1)
     (let ((from-function nil))
       (prin1 '(1 2) (lambda (char) (push char from-function)))
       (list (with-output-to-string (prin1 '(1 2)))
             (progn (prin1 '(1 2) (current-buffer)) (buffer-string))
             (apply #'string (nreverse from-function))
             (prin1-to-string '(1 2))
             (prin1-to-string '(1 2) t)
             (format "%S %s" '(1 2) '(3 4))
             (error-message-string '(error "x" (1 2))))))))

;; The local value differs from a non-default global one in both directions.
(par-fmt2-state-output
 '(buffer-local-over-default)
 (lambda ()
   (let (result)
     (dolist (case '((print-integers-as-characters t 97)
                     (print-escape-newlines t "a\nb")
                     (float-output-format "%.2f" 1.5)))
       (let* ((name (car case))
              (old (default-value name)))
         (unwind-protect
             (progn
               (set-default name (nth 1 case))
               (with-temp-buffer
                 (set (make-local-variable name) nil)
                 (push (list (prin1-to-string (nth 2 case))
                             (format "%S" (nth 2 case))
                             (format "%s" (nth 2 case)))
                       result)))
           (set-default name old))))
     (nreverse result))))

(par-fmt2-state-output
 '(gensym-and-unreadable)
 (lambda ()
   (let ((symbol (make-symbol "a")))
     (list (let ((print-gensym t) (print-circle t))
             (prin1-to-string (list symbol symbol)))
           (let ((print-gensym t))
             (list (prin1-to-string (list symbol (make-symbol "12") (make-symbol "")))
                   (format "%s %s" symbol (list symbol))))
           (mapcar (lambda (result)
                     (let ((print-unreadable-function (lambda (_o _e) result)))
                       (prin1-to-string (list (make-marker)))))
                   '(nil t "" 5 "x"))))))

(par-fmt2-state-output
 '(integers-as-characters)
 (lambda ()
   (let ((print-integers-as-characters t))
     (list (mapcar (lambda (n)
                     (list (prin1-to-string n) (prin1-to-string n t)
                           (format "%s" n) (format "%S" n)))
                   '(97 0 -1 8 9 10 12 13 32 34 39 40 59 92 125 127 160 173 768 955
                        12354 #x378 #xe000 #x1f600 #x10ffff #x110000 #x3fffff))
           (prin1-to-string '(97 (98 . 99) [59 63] "a"))
           (format "%d %c" 97 97)
           (error-message-string '(error "x" 97))
           (with-output-to-string (princ 97) (prin1 40))
           (with-temp-buffer
             (prin1 '(97) (current-buffer)) (princ 98 (current-buffer))
             (buffer-string))))))

(princ "standard-output-stream" t)
(terpri)
