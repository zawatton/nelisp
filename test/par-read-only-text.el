;;; par-read-only-text.el --- `read-only' text property checks -*- lexical-binding: t; -*-
(when (boundp 'nelisp--current-buffer) (require 'emacs-buffer-builtins))

;; textprop.c verify_interval_modification: insertion next to read-only text
;; follows front-sticky / rear-nonsticky; a change inside it needs
;; `inhibit-read-only' (t, a list holding the value, or the text property).
;; The check runs before `before-change-functions'.

(defvar prot-hooks nil)
(defun prot-try (setup op)
  "Make \"abcdef\" with SETUP applied, run OP, and report the outcome."
  (with-temp-buffer
    (insert "abcdef")
    (let ((inhibit-read-only t)) (funcall setup))
    (setq prot-hooks nil)
    (let* ((before-change-functions (list (lambda (b e) (push (list 'before b e) prot-hooks))))
           (r (condition-case err (progn (funcall op) 'ok) (error (list 'error (car err) (cdr err))))))
      (list r (buffer-substring-no-properties (point-min) (point-max)) (nreverse prot-hooks)))))

(defun prot-out (name x) (prin1 (cons name x)) (terpri))

(let ((ro (lambda () (put-text-property 3 5 'read-only t)))
      (ro-str (lambda () (put-text-property 3 5 'read-only "protected")))
      (ro-front (lambda () (add-text-properties 3 5 '(read-only t front-sticky (read-only)))))
      (ro-rear-ns (lambda () (add-text-properties 3 5 '(read-only t rear-nonsticky (read-only)))))
      (ro-rear-t (lambda () (add-text-properties 3 5 '(read-only t rear-nonsticky t))))
      (ro-sym (lambda () (put-text-property 3 5 'read-only 'mine)))
      (ro-inh (lambda () (add-text-properties 3 5 '(read-only t inhibit-read-only t))))
      (ro-cat (lambda () (put 'prot-cat 'read-only t) (put-text-property 3 5 'category 'prot-cat))))
  ;; Insertion at the front edge, inside, and at the rear edge.
  (dolist (pos '(3 4 5))
    (prot-out (list 'insert pos 'plain) (prot-try ro (lambda () (goto-char pos) (insert "Z"))))
    (prot-out (list 'insert pos 'front) (prot-try ro-front (lambda () (goto-char pos) (insert "Z"))))
    (prot-out (list 'insert pos 'rear-ns) (prot-try ro-rear-ns (lambda () (goto-char pos) (insert "Z"))))
    (prot-out (list 'insert pos 'rear-t) (prot-try ro-rear-t (lambda () (goto-char pos) (insert "Z"))))
    (prot-out (list 'insert pos 'category) (prot-try ro-cat (lambda () (goto-char pos) (insert "Z")))))
  (prot-out '(insert-char 4) (prot-try ro (lambda () (goto-char 4) (insert-char ?Z 2))))
  (prot-out '(before-markers 5) (prot-try ro (lambda () (goto-char 5) (insert-before-markers "Z"))))
  (prot-out '(string-value 4) (prot-try ro-str (lambda () (goto-char 4) (insert "Z"))))
  ;; Deletion over and next to the protected text.
  (prot-out '(delete inside) (prot-try ro (lambda () (delete-region 3 4))))
  (prot-out '(delete overlap) (prot-try ro (lambda () (delete-region 2 4))))
  (prot-out '(delete outside) (prot-try ro (lambda () (delete-region 5 7))))
  (prot-out '(delete-char) (prot-try ro (lambda () (goto-char 4) (delete-char -1))))
  (prot-out '(erase) (prot-try ro (lambda () (erase-buffer))))
  (prot-out '(delete category) (prot-try ro-cat (lambda () (delete-region 3 4))))
  ;; inhibit-read-only as t, as a list, and as a text property.
  (prot-out '(inhibit t) (prot-try ro (lambda () (let ((inhibit-read-only t)) (delete-region 3 4)))))
  (prot-out '(inhibit list-hit) (prot-try ro-sym (lambda () (let ((inhibit-read-only '(mine))) (delete-region 3 4) (goto-char 4) (insert "Z")))))
  (prot-out '(inhibit list-miss) (prot-try ro-sym (lambda () (let ((inhibit-read-only '(other))) (delete-region 3 4)))))
  (prot-out '(inhibit property) (prot-try ro-inh (lambda () (delete-region 3 5))))
  (prot-out '(inhibit property-insert) (prot-try ro-inh (lambda () (goto-char 4) (insert "Z"))))
  ;; Narrowing: the edge of the accessible region has no outside neighbour.
  (prot-out '(narrowed) (prot-try ro (lambda () (narrow-to-region 5 7) (goto-char 5) (insert "Z")))))
