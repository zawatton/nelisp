;;; par-time-mktime-cache.el --- local encode-time cache parity cases -*- lexical-binding: t; -*-

(require 'org)

(defvar par-time-mktime-cache-result nil)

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
  ;; In one local-zone identity, the same ambiguous input can choose a
  ;; different fold occurrence when gnulib's prior offset seed changes.
  (set-time-zone-rule "America/New_York")
  (let* ((dst-seed (encode-time '(0 30 12 15 7 2026 nil -1 nil)))
         (fold-after-dst (encode-time fold))
         (std-seed (encode-time '(0 30 12 15 1 2026 nil -1 nil)))
         (fold-after-std (encode-time fold)))
    (push (list 'seed-context dst-seed fold-after-dst std-seed fold-after-std)
          rows))
  ;; Switching away and back checks that cached local-zone results remain
  ;; separated by the live zone identity.
  (set-time-zone-rule "UTC0")
  (let ((utc-again (encode-time fold)))
    (set-time-zone-rule "America/New_York")
    (push (list 'zone-switch utc-again (encode-time fold)
                (org-time-string-to-time "<2026-11-01 Sun 01:30>")) rows))
  (set-time-zone-rule "Asia/Tokyo")
  (push (list 'tokyo (encode-time ordinary)
              (org-time-string-to-time "<2026-01-15 Thu 09:15>")) rows)
  (setq par-time-mktime-cache-result (nreverse rows))
  (prin1 par-time-mktime-cache-result)
  (terpri))
