;;; nelisp-fx-loopy-branch-test.el --- First-call loop admission -*- lexical-binding: t; -*-
(require 'ert)
;; Exercise the actual prelude definition without booting the standalone
;; image or loading the rest of the prelude into the GNU host.
(let ((source (expand-file-name "../scripts/nelisp-stdlib-prelude.el"
                                (file-name-directory load-file-name))))
  (with-temp-buffer
    (insert-file-contents source)
    (goto-char (point-min))
    (dolist (name '(nelisp--fx-loopy-p nelisp--live-loop-p))
      (goto-char (point-min))
      (re-search-forward (concat "^(defun " (symbol-name name) " "))
      (goto-char (match-beginning 0))
      (eval (read (current-buffer)) t))))

(defun fx-loop-admitted-p (body)
  (and (nelisp--fx-loopy-p body) (nelisp--live-loop-p body)))

(defvar fx-loop-branch-flag t)
(ert-deftest fx-loop-conservative-first-scan ()
  (should (nelisp--fx-loopy-p '((if t 1 (while nil 2)))))
  (should-not (nelisp--fx-loopy-p '((if t 1 2)))))
(ert-deftest fx-loop-skips-second-scan-without-loops ()
  (let ((old (symbol-function 'nelisp--live-loop-p)))
    (unwind-protect
        (progn
          (fset 'nelisp--live-loop-p (lambda (_) (error "Unexpected rescan")))
          (should-not (fx-loop-admitted-p '((if t 1 2)))))
      (fset 'nelisp--live-loop-p old))))
(ert-deftest fx-loop-inactive-special-branch ()
  (let ((fx-loop-branch-flag t))
    (should-not (fx-loop-admitted-p
                 '((if fx-loop-branch-flag 1 (while nil 2)))))))
(ert-deftest fx-loop-active-special-branch ()
  (let ((fx-loop-branch-flag nil))
    (should (fx-loop-admitted-p
             '((if fx-loop-branch-flag 1 (while nil 2)))))))
(ert-deftest fx-loop-nested-admission ()
  (let ((fx-loop-branch-flag t))
    (should-not (fx-loop-admitted-p
                 '((pcase-let ((x (get-value)))
                     (when x
                       (if fx-loop-branch-flag (use x)
                         (cl-loop for y in x do (use y))))))))))
(ert-deftest fx-loop-does-not-evaluate-arbitrary-tests ()
  (should (fx-loop-admitted-p
           '((if (error "Do not evaluate") nil (while nil 1)))))
  (should (fx-loop-admitted-p
           '((if fx-loop-unbound-test nil (dolist (x nil) x))))))
(ert-deftest fx-loop-literals-and-unconditional-loop ()
  (should-not (fx-loop-admitted-p '((if t 1 (while nil 2)))))
  (should (fx-loop-admitted-p '((if nil 1 (while nil 2)))))
  (should (fx-loop-admitted-p '((dotimes (_ n) (use _))))))
