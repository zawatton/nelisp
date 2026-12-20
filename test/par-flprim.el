;;; par-flprim.el --- match-beginning / match-end through compiled code -*- lexical-binding: t; -*-

(defun par-flprim-try (thunk)
  (condition-case err (funcall thunk) (error (list 'err (car err)))))

(let ((mb (byte-compile (lambda (n) (match-beginning n))))
      (me (byte-compile (lambda (n) (match-end n)))))
  (dolist (spec '(("\\(a\\)\\(b\\)?c" "xac") ("abc" "zzabc") ("\\(\\)" "") ("x\\(y\\)\\(z\\)\\(w\\)" "..xyzw")))
    (string-match (car spec) (cadr spec))
    (dolist (n '(0 1 2 3 4 10 -1 a nil))
      (prin1 (list (car spec) n
                   (par-flprim-try (lambda () (funcall mb n)))
                   (par-flprim-try (lambda () (funcall me n)))))
      (terpri)))
  ;; buffer matches, narrowed buffer, set-match-data with markers
  (with-temp-buffer
    (insert "hello world foo")
    (goto-char (point-min))
    (re-search-forward "\\(wor\\)\\(ld\\)")
    (dolist (n '(0 1 2 3)) (prin1 (list n (funcall mb n) (funcall me n))) (terpri))
    (narrow-to-region 3 8)
    (dolist (n '(0 1 2)) (prin1 (list n (funcall mb n) (funcall me n))) (terpri))
    (widen)
    (set-match-data (list (copy-marker 2) (copy-marker 5) nil nil 7 9))
    (dolist (n '(0 1 2 3)) (prin1 (list n (funcall mb n) (funcall me n))) (terpri))
    (set-match-data nil)
    (prin1 (list (funcall mb 0) (funcall me 0))) (terpri)
    (set-match-data '(1 4))
    (prin1 (list (funcall mb 0) (funcall me 0) (funcall mb 1) (funcall me 1))) (terpri))
  ;; save-match-data restores; the compiled call sees the restored data
  (string-match "b" "abc")
  (save-match-data (string-match "c" "abc") (prin1 (list (funcall mb 0) (funcall me 0))))
  (prin1 (list (funcall mb 0) (funcall me 0))) (terpri))

;; three-argument shapes the opcode path never sees: apply / funcall by symbol
(string-match "\\(b\\)" "abc")
(prin1 (list (apply #'match-beginning '(1)) (funcall #'match-end 1) (par-flprim-try (lambda () (match-beginning)))))
(terpri)
;; cl-letf and advice on the function cell do not change what the interpreter-visible call does
(require 'cl-lib)
(string-match "\\(b\\)" "abc")
(let ((cf (byte-compile (lambda () (string-match "\\(b\\)" "abc") (match-beginning 0)))))
  (string-match "\\(b\\)" "abc")
  (prin1 (cl-letf (((symbol-function 'match-beginning) (lambda (_n) 'patched)))
           (list (match-beginning 0) (funcall cf)))))
(terpri)
