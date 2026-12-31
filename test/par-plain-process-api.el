;;; par-plain-process-api.el --- Plain start process and ERT APIs -*- lexical-binding: t; -*-
(defun par-plain-doc () "A doc string." 17)
(prin1 (documentation 'par-plain-doc))
(terpri)
(prin1 (sleep-for 0.01))
(terpri)
(let ((p (make-process :name "plain-api" :command '("cat")
                       :connection-type 'pipe :coding 'binary :sentinel #'ignore)))
  (unwind-protect
      (progn
        (prin1 (process-type p)) (terpri)
        (prin1 (set-process-plist p '(abc 123))) (terpri)
        (prin1 (process-get p 'abc)) (terpri)
        (prin1 (process-plist p)) (terpri)
        (prin1 (process-coding-system p)) (terpri)
        (when (not (eq system-type 'windows-nt))
          (prin1 (= 0 (signal-process p 0))) (terpri))
        (when (eq system-type 'windows-nt)
          (prin1 (fboundp 'signal-process)) (terpri)))
    (delete-process p)))

(with-temp-buffer
  (let ((p (make-pipe-process :name "plain-pipe" :buffer (current-buffer)
                              :coding 'binary :sentinel #'ignore)))
    (unwind-protect
        (progn
          (prin1 (list (process-type p) (process-coding-system p))) (terpri)
          (prin1 (set-process-plist p '(:buffer user abc 123))) (terpri)
          (prin1 (list (process-get p :buffer) (process-get p 'abc)
                       (eq (process-buffer p) (current-buffer)))) (terpri))
      (delete-process p))))
(prin1 (condition-case err (process-get 42 'key) (error (car err))))
(terpri)

(require 'ert)
(ert-deftest par-plain-api-failure ()
  (should (equal "actual\n" "expected\n")))
(ert-deftest par-plain-api-success () (should t))
(let ((stats (ert-run-tests-batch "^par-plain-api-")))
  (prin1 (list (ert-stats-completed stats) (ert-stats-completed-unexpected stats)))
  (terpri))
