;;; par-cxnet2-call-process-directory-program.el --- call-process search parity -*- lexical-binding: t; -*-

(dolist (case '(("." directory)
                ("./." relative-directory)
                ("sh" executable)
                ("cxnet2-no-such-program" missing)))
  (prin1
   (cons (cadr case)
         (condition-case err
             (call-process (car case) nil nil nil "-c" "exit 0")
           (error err))))
  (terpri))
