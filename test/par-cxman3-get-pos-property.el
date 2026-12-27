;;; -*- lexical-binding: t; -*-
(with-temp-buffer
  (insert "ab")
  (put-text-property 1 2 'demo 'first)
  (prin1 (list (get-pos-property 1 'demo)
               (get-pos-property 2 'demo)
               (get-pos-property 1 'demo (current-buffer))
               (condition-case e (get-pos-property "bad" 'demo)
                 (error (cons 'error e)))
               (condition-case e (get-pos-property 1)
                 (error (cons 'error e)))))
  (terpri))
