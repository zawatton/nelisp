(progn (setq ap (byte-compile '(lambda (f a) (condition-case e (apply f a) ((debug t) e)))))
 (setq fu (byte-compile '(lambda (f) (condition-case e (funcall f) ((debug t) e)))))
(prin1 (list (funcall fu 'no-such) )) (terpri)(prin1 (list (funcall ap 'no-such '(1)) )) (terpri) (prin1 (funcall ap 'no-such nil))
)
