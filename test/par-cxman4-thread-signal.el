;;; par-cxman4-thread-signal.el --- Thread signal parity -*- lexical-binding: t; -*-

(prin1 (list (thread--blocker (current-thread))
             (condition-case err
                 (thread-signal (current-thread) 'error '(cxman4-signal))
               (error (list (car err) (cdr err))))))
(terpri)
(prin1 (list (condition-case err (thread-signal)
               (error (list (car err) (cdr err))))
             (condition-case err (thread-signal (current-thread) 'error nil nil)
               (error (list (car err) (cdr err))))
             (condition-case err (thread--blocker nil)
               (error (list (car err) (cdr err))))))
(terpri)
