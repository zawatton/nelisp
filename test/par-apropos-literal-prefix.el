;;; par-apropos-literal-prefix.el --- Apropos prefix filtering -*- lexical-binding: t; -*-

(let ((names '("nl-apr-s-a" "nl-apr-S-b" "nl-apr-ſ-c"
               "before-nl-apr-s-d" "other-nl-apr-e"))
      (case-fold-search t))
  (dolist (name names)
    (intern name))
  (dolist (pattern '("\\`nl-apr-s-" "nl-apr-s-" "\\`nl-apr-s-\\|nl-apr-e\\'"))
    (let (called)
      (prin1
       (list pattern
             (mapcar #'symbol-name (apropos-internal pattern))
             (mapcar #'symbol-name
                     (apropos-internal
                      pattern
                      (lambda (symbol)
                        (push (list (symbol-name symbol) (match-data)) called)
                        (string-suffix-p "-b" (symbol-name symbol)))))
             (sort called (lambda (a b) (string< (car a) (car b))))))
      (terpri)))
  (let ((case-fold-search nil))
    (prin1 (mapcar #'symbol-name (apropos-internal "\\`nl-apr-s-")))
    (terpri))
  (prin1 (condition-case err (apropos-internal "\\`nl-apr-[")
           (invalid-regexp err)))
  (terpri))
