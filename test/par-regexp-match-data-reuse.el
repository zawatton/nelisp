;;; par-regexp-match-data-reuse.el --- Match register forms and reuse -*- lexical-binding: t; -*-

(defun regexp-test-registers (data)
  (mapcar (lambda (value)
            (cond ((markerp value) (list 'marker (marker-position value)))
                  ((bufferp value) 'buffer)
                  (t value)))
          data))

(defun regexp-test-register-row (row &rest values)
  (prin1 (cons row values))
  (terpri))

(set-match-data (list 1 7 nil nil 3 6 nil nil))
(regexp-test-register-row 'integer (match-data) (match-data t)
                          (match-beginning 1) (match-end 2))
(let ((short (list 'old)) (long (make-list 9 'old)))
  (regexp-test-register-row 'reuse (eq short (match-data nil short)) short
                            (eq long (match-data t long)) long))
(set-match-data nil)
(regexp-test-register-row 'clear (match-data) (match-beginning 0))

(with-temp-buffer
  (insert "xab")
  (let* ((start (copy-marker 2)) (end (copy-marker 4))
         (source (list start end nil nil 3 4)))
    (set-match-data source t)
    (regexp-test-register-row 'set-markers
                              (regexp-test-registers (match-data))
                              (regexp-test-registers (match-data t))
                              source (marker-position start) (marker-position end)))
  (goto-char 1)
  (re-search-forward "\\(z\\)?a\\(b\\)")
  (let* ((first (copy-marker 1)) (last (copy-marker 2))
         (reuse (list first last 'old 'old 'old 'old 'tail)))
    (regexp-test-register-row 'reseat (eq reuse (match-data nil reuse t))
                              (regexp-test-registers reuse)
                              (marker-position first) (marker-position last)
                              (regexp-test-registers (match-data t)))
    (goto-char 1)
    (insert "!")
    (regexp-test-register-row 'marker-movement (regexp-test-registers reuse))))
