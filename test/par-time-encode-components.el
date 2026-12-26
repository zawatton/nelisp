;;; par-time-encode-components.el --- local encode-time component parity cases -*- lexical-binding: t; -*-


(defvar par-time-encode-components-result nil)

(defun par-time-encode-components-capture (form)
  (condition-case err
      (eval form)
    (error (list (car err) (error-message-string err)))))

(let ((fold '(0 30 1 1 11 2026 nil -1 nil))
      (gap '(0 30 2 8 3 2026 nil -1 nil))
      (ordinary '(0 15 9 15 1 2026 nil -1 nil))
      rows)
  (set-time-zone-rule "UTC0")
  (push (list 'utc (encode-time ordinary)) rows)
  (set-time-zone-rule "America/New_York")
  (push (list 'fold
              (mapcar (lambda (dst)
                        (encode-time (list 0 30 1 1 11 2026 nil dst nil)))
                      '(-1 nil t)))
        rows)
  (push (list 'gap
              (mapcar (lambda (dst)
                        (encode-time (list 0 30 2 8 3 2026 nil dst nil)))
                      '(-1 nil t)))
        rows)
  ;; The same ambiguous input can choose a different fold occurrence when
  ;; gnulib's prior offset seed changes.
  (set-time-zone-rule "America/New_York")
  (let* ((dst-seed (encode-time '(0 30 12 15 7 2026 nil -1 nil)))
         (fold-after-dst (encode-time fold))
         (std-seed (encode-time '(0 30 12 15 1 2026 nil -1 nil)))
         (fold-after-std (encode-time fold)))
    (push (list 'seed-context dst-seed fold-after-dst std-seed fold-after-std)
          rows))
  ;; Switching zones checks the local-zone identity and timestamp behavior.
  (set-time-zone-rule "UTC0")
  (let ((utc-again (encode-time fold)))
    (set-time-zone-rule "America/New_York")
    (push (list 'zone-switch utc-again (encode-time fold)
                (encode-time fold)) rows))
  (set-time-zone-rule "Asia/Tokyo")
  (push (list 'tokyo (encode-time ordinary)
              (encode-time ordinary)) rows)
  (set-time-zone-rule "UTC0")
  (push (list 'validation
              (mapcar #'par-time-encode-components-capture
                      '((encode-time '(1 2 3))
                        (encode-time '(bad 0))
                        (encode-time '(bad bad 0 1 1 2026))
                        (encode-time '(0 bad 0 1 1 2026))
                        (encode-time '(999999999999999999999 0 0 1 1 2026))
                        (and (encode-time '(1.5 0 0 1 1 2026)) 'float-accepted)
                        (encode-time '(3/2 0 0 1 1 2026))
                        (encode-time '((3 . 2) 0 0 1 1 2026))
                        (encode-time '((3 . 0) 0 0 1 1 2026))
                        (and (encode-time '(nil 0 0 1 1 2026)) 'nil-accepted)))
              (mapcar (lambda (month)
                        (encode-time (list 0 0 0 1 month 2026)))
                      '(0 -1 13))
              (mapcar (lambda (current-time-list)
                        (let ((current-time-list current-time-list))
                          (encode-time '(0 0 0 1 1 2026))))
                      '(nil t)))
        rows)
  (setq par-time-encode-components-result (nreverse rows))
  (prin1 par-time-encode-components-result)
  (terpri))
