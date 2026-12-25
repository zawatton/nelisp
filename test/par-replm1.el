;;; par-replm1.el --- replacement across gap positions -*- lexical-binding: t; -*-

;; Empty marker tables and buffers without a marker table are distinct in
;; the native buffer record. Check that the ordinary marker-free buffer is
;; eligible when the primitive is available.
(when (subrp (symbol-function 'nelisp--gb-replace-plain))
  (with-temp-buffer
    (insert "cat dog")
    (unless (and (nelisp--gb-replace-plain (current-buffer) 1 4 "pet")
                 (equal (buffer-string) "pet dog")
                 (= (point) 4))
      (error "Native replacement failed in a marker-free buffer"))))

(dolist (fixture '((2 . "Ω") (2 . "Q") (8 . "Q") (14 . "Q")))
  (with-temp-buffer
    (insert "x éα élève z y")
    ;; An insert followed by a delete places the physical gap before, inside
    ;; or after the match. The following search does not need to move it.
    (goto-char (car fixture))
    (insert "!")
    (delete-char -1)
    (narrow-to-region 3 13)
    (buffer-enable-undo)
    (setq buffer-undo-list nil)
    (set-buffer-modified-p t)
    (goto-char (point-min))
    (search-forward "élève")
    (let ((before (copy-marker 6))
          (after (copy-marker 11 t))
          (hooks nil))
      (let ((before-change-functions
             (list (lambda (beg end) (push (list 'before beg end) hooks))))
            (after-change-functions
             (list (lambda (beg end old) (push (list 'after beg end old) hooks)))))
        (replace-match (cdr fixture) t t))
      (prin1 (list (buffer-string) (point) (point-min) (point-max)
                   (marker-position before) (marker-position after)
                   (match-beginning 0) (match-end 0)
                   buffer-undo-list (nreverse hooks)))
      (terpri))))

(with-temp-buffer
  (insert "UP-CASE")
  (let ((table (copy-syntax-table)))
    (modify-syntax-entry ?- "w" table)
    (set-syntax-table table))
  (goto-char (point-min))
  (re-search-forward "\\(UP-CASE\\)")
  (replace-match "<x\\1>/\\&" nil nil nil 1)
  (prin1 (list (buffer-string) (point) (match-beginning 1) (match-end 1)))
  (terpri))
