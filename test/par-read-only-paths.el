;;; par-read-only-paths.el --- Read-only text through other edit paths -*- lexical-binding: t; -*-

;; Each edit path checks read-only text once, as prepare_to_modify_buffer
;; does, and keeps text properties and point the GNU way.

(defun rop-ro () (let (r) (dotimes (i (buffer-size)) (push (get-text-property (1+ i) 'read-only) r)) (nreverse r)))
(defun rop-run (name setup op)
  (with-temp-buffer
    (insert "abc def\nXYZ")
    (let ((inhibit-read-only t)) (funcall setup))
    (goto-char 3)
    (let ((r (condition-case err (progn (funcall op) 'ok) (error (car err)))))
      (prin1 (list name r (subst-char-in-string ?\n ?| (buffer-substring-no-properties (point-min) (point-max))) (point) (rop-ro)))
      (terpri))))

(let ((ro (lambda () (put-text-property 2 5 'read-only 'p)))
      (ro-inh (lambda () (add-text-properties 2 5 '(read-only p inhibit-read-only t)))))
  ;; Property bookkeeping after inhibited edits next to protected text.
  (rop-run 'delete-char ro (lambda () (let ((inhibit-read-only t)) (delete-char -1))))
  (rop-run 'insert-inside ro (lambda () (let ((inhibit-read-only t)) (insert "FILE"))))
  (rop-run 'newline-inherit ro (lambda () (let ((inhibit-read-only t)) (newline))))
  ;; Property changes are modifications too.
  (rop-run 'put-property ro (lambda () (put-text-property 2 4 'face 'bold)))
  (rop-run 'put-property-same ro (lambda () (put-text-property 2 4 'read-only 'p)))
  (rop-run 'put-property-inhibit ro (lambda () (let ((inhibit-read-only t)) (put-text-property 2 4 'face 'bold))))
  ;; One check for the whole change, before anything moves.
  (rop-run 'transpose ro (lambda () (transpose-regions 1 4 5 8)))
  (rop-run 'transpose-inhibit ro-inh (lambda () (transpose-regions 1 4 5 8)))
  (rop-run 'upcase-inhibit-prop ro-inh (lambda () (upcase-region 1 6)))
  (rop-run 'translate ro (lambda () (translate-region 1 6 (let ((s (make-string 256 0))) (dotimes (i 256) (aset s i i)) (aset s ?b ?B) s))))
  (rop-run 'translate-inhibit ro (lambda () (let ((inhibit-read-only t)) (translate-region 1 6 (let ((s (make-string 256 0))) (dotimes (i 256) (aset s i i)) (aset s ?b ?B) s)))))
  (rop-run 'replace-match ro (lambda () (goto-char 1) (search-forward "abc") (replace-match "ABC" t t)))
  (rop-run 'subst-inhibit-prop ro-inh (lambda () (subst-char-in-region 1 6 ?b ?B))))

;; An interactive RET runs `post-self-insert-hook', so electric indentation
;; indents the new line.
(with-temp-buffer
  (emacs-lisp-mode)
  (insert "(defun f ()")
  (let ((last-command-event ?\r)) (call-interactively #'newline))
  (insert "x")
  (prin1 (list 'newline-electric (subst-char-in-string ?\n ?| (buffer-substring-no-properties (point-min) (point-max)))))
  (terpri))
