;; -*- lexical-binding: t -*-
;; Regexp cost per call by kind of use. Run from the repository root on NeLisp (baked dump) and GNU 31.1:
;;   GNU:    emacs-31.1 -Q --batch -l bench/regexp/rx.el
;;   NeLisp: ./target/nelisp --cold-load-from build/nemacs-runtime.dump --eval '(progn (nemacs-runtime-dump-reinit) (load (expand-file-name "bench/regexp/rx.el") nil t t))'
;; Columns: name, calls, microseconds per call (best of 3), result (must be equal).
(defvar rx-out nil)
(defmacro rt (name calls &rest body) `(let ((best 1e9) (n ,calls) (r nil)) (dotimes (_ 3) (let ((t0 (float-time))) (setq r (progn ,@body)) (setq best (min best (- (float-time) t0))))) (when (functionp n) (setq n r)) (princ (format "%-34s\t%d\t%.3f\t%S\n" ,name n (/ (* 1e6 best) n) (if (numberp r) r (and r t))))))
(defalias 'sf (byte-compile (lambda (re) (goto-char 1) (let ((n 0)) (while (re-search-forward re nil t) (setq n (1+ n))) n))))
(defalias 'sb (byte-compile (lambda (re) (goto-char (point-max)) (let ((n 0)) (while (re-search-backward re nil t) (setq n (1+ n))) n))))
(defalias 'sm (byte-compile (lambda (re s k) (let ((r nil)) (dotimes (_ k) (setq r (string-match re s))) r))))
(defalias 'smp (byte-compile (lambda (re s k) (let ((r nil)) (dotimes (_ k) (setq r (string-match-p re s))) r))))
(defalias 'la (byte-compile (lambda (re k) (let ((r nil)) (dotimes (_ k) (setq r (looking-at re))) r))))
(defalias 'em (byte-compile (lambda (k) (dotimes (_ k)) k)))
(with-temp-buffer (insert-file-contents (or (getenv "RX_SUBR") (expand-file-name "vendor/emacs-lisp/subr.el"))) (fundamental-mode)
 (rt "empty loop" 100000 (em 100000))
 (rt "fwd [a-z]+ (short matches)" #'ignore (sf "[a-z]+")) (rt "fwd \\_<[a-z-]+\\_>" #'ignore (sf "\\_<[a-z-]+\\_>")) (rt "fwd \\<\\w+\\>" #'ignore (sf "\\<\\w+\\>"))
 (rt "fwd ^.*$ lines" #'ignore (let ((n 0)) (goto-char 1) (while (and (not (eobp)) (re-search-forward "^.*$" nil t)) (setq n (1+ n)) (forward-char 1)) n)) (rt "fwd (defun \\([^ ]+\\)" #'ignore (sf "(defun \\([^ ]+\\)"))
 (rt "fwd alternation 336 hits" #'ignore (sf "\\(foo\\|when\\|unless\\)")) (rt "fwd miss, whole buffer" 1 (goto-char 1) (re-search-forward "qqzzx[0-9]" nil t)) (rt "fwd miss nested, whole buffer" 1 (goto-char 1) (re-search-forward "\\([a-z]+-\\)*[a-z]+@@" nil t))
 (rt "bwd [a-z]+-" #'ignore (sb "[a-z]+-")) (rt "bwd ^(def" #'ignore (sb "^(def")) (goto-char 5000)
 (rt "looking-at hit" 50000 (la "[^\n]*" 50000)) (rt "looking-at miss" 50000 (la "zzz[a-z]" 50000)))
(rt "string-match short hit" 50000 (sm "b\\(c+\\)d" "xxabccdyy" 50000)) (rt "string-match short miss" 50000 (sm "b\\(c+\\)e" "xxabccdyy" 50000)) (rt "string-match-p" 50000 (smp "\\.el\\'" "/usr/share/emacs/foo.el" 50000))
(rt "string-match 338k miss" 1 (let ((s (with-temp-buffer (insert-file-contents (or (getenv "RX_SUBR") (expand-file-name "vendor/emacs-lisp/subr.el"))) (buffer-string)))) (sm "qqzzx[0-9]" s 1) 1))
(rt "replace-regexp-in-string" 3000 (let (r) (dotimes (_ 3000) (setq r (replace-regexp-in-string "[ \t]+" "-" "a b  c   d e"))) r)) (rt "split-string words" 3000 (let (r) (dotimes (_ 3000) (setq r (split-string "a b  c   d e" "[ ]+"))) r))
(with-temp-buffer (dotimes (_ 3000) (insert "日本語の文章 と word 混在\n")) (rt "fwd multibyte [あ-ん]+" #'ignore (sf "[あ-ん]+")) (rt "fwd multibyte \\w+" #'ignore (sf "\\w+")))
(with-temp-buffer (dotimes (_ 3000) (insert "the cat and The dog\n")) (rt "replace-match loop" 6000 (let ((n 0)) (goto-char 1) (while (re-search-forward "cat\\|dog" nil t) (replace-match "cat" t t) (setq n (1+ n))) (goto-char 1) (while (re-search-forward "cat" nil t) (replace-match "dog" t t)) n)))
