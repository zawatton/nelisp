;; -*- lexical-binding: t; -*-
(defun cxman3-read-only-probe (thunk)
  (condition-case err (funcall thunk)
    (error (list 'error (car err) (cdr err)))))
(with-temp-buffer
  (insert "abc")
  (let ((writable (barf-if-buffer-read-only)))
    (setq buffer-read-only t)
    (let ((blocked (cxman3-read-only-probe #'barf-if-buffer-read-only)))
      (let ((allowed (let ((inhibit-read-only t)) (barf-if-buffer-read-only))))
        (setq inhibit-read-only nil)
        (let ((inhibit-read-only t)) (put-text-property 1 2 'inhibit-read-only t))
        (let ((property-allowed (barf-if-buffer-read-only 1)))
          (prin1 (list writable blocked allowed property-allowed
                       (cxman3-read-only-probe (lambda () (barf-if-buffer-read-only 'bad)))
                       (cxman3-read-only-probe (lambda () (barf-if-buffer-read-only 1 2)))))
          (terpri))))))
