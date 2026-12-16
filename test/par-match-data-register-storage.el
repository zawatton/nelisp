;;; par-match-data-register-storage.el --- Match data copies and provenance -*- lexical-binding: t; -*-

(defvar par-match-data-origin nil)

(defun par-match-data-view (data)
  (mapcar (lambda (item)
            (cond ((markerp item)
                   (list 'marker (marker-position item)
                         (and (marker-buffer item) 'live)))
                  ((bufferp item) (if (buffer-live-p item) 'live 'dead))
                  (t item)))
          data))

(defun par-match-data-read ()
  (funcall 'match-data))

(let ((read (byte-compile #'par-match-data-read))
      (buffer (generate-new-buffer " *par-match-registers*")))
  (unwind-protect
      (let (snapshot marker-copy buffer-data string-data)
        (with-current-buffer buffer
          (setq-local par-match-data-origin 'local)
          (insert "abc")
          (let ((input (list (copy-marker 1) (copy-marker 4)
                             nil nil (copy-marker 2) (copy-marker 3))))
            (set-match-data input t)
            (setq marker-copy (funcall read)
                  snapshot (match-data t)
                  buffer-data (list par-match-data-origin input
                                    (par-match-data-view marker-copy)
                                    (par-match-data-view snapshot)))))
        (kill-buffer buffer)
        (set-match-data snapshot)
        (let* ((dead (par-match-data-view (funcall read)))
               (dead-int (par-match-data-view (match-data t)))
               (killed (par-match-data-view marker-copy)))
          (set-match-data marker-copy)
          (let ((detached (match-data t)))
            (string-match "\\(a\\)\\(z\\)?\\(b\\)" "abc")
            (let ((reuse (list (make-marker) 'stale)))
              (setq string-data (list (eq reuse (match-data t reuse t)) reuse)))
            (let ((owner (symbol-function 'match-data)))
              (unwind-protect
                  (progn
                    (fset 'match-data (lambda (&rest _) 'replacement))
                    (prin1 (list buffer-data dead dead-int killed detached
                                 string-data (funcall read))))
                (fset 'match-data owner))))))
    (when (buffer-live-p buffer) (kill-buffer buffer)))
  (terpri))

(let ((data (list 0 3 1 2 2 3)))
  (set-match-data data)
  (setcar data 99)
  (let ((result (match-data)))
    (setcar result 99)
    (prin1 (list (match-data) (match-beginning 0) (= (match-beginning 0) 99))))
  (terpri))

(with-temp-buffer
  (insert "abc")
  (let ((owner (symbol-function 'make-marker)))
    (unwind-protect
        (progn
          (fset 'make-marker (lambda () (error "Public marker constructor called")))
          (set-match-data (list 1 4 (current-buffer)))
          (prin1 (condition-case err (par-match-data-view (match-data))
                   (error (list 'unexpected-call (car err))))))
      (fset 'make-marker owner)))
  (terpri))

;; A native whole-match may use packed registers. Reading them must still
;; use the internal marker constructor when the public function is replaced.
(with-temp-buffer
  (insert "abc")
  (goto-char 1)
  (re-search-forward "b")
  (let ((owner (symbol-function 'make-marker)))
    (unwind-protect
        (progn
          (fset 'make-marker (lambda () (error "Public marker constructor called")))
          (prin1 (condition-case err
                     (list 'whole-buffer (par-match-data-view (match-data))
                           (par-match-data-view (match-data t)))
                   (error (list 'unexpected-call (car err))))))
      (fset 'make-marker owner)))
  (terpri))
