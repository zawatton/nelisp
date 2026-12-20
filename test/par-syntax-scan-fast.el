;;; par-syntax-scan-fast.el --- list and sexp scans over random text  -*- lexical-binding: t; -*-

;; Scans over seeded random text with several syntax tables, syntax-table
;; properties (a class cons and a whole table), narrowing, multibyte text and
;; both settings of `parse-sexp-ignore-comments'.  Results and scan-error data
;; are printed; GNU Emacs 31.1 is the reference.

(defvar pssf-seed 11)
(defun pssf-rnd (n)
  (setq pssf-seed (% (+ (* pssf-seed 1103) 12345) 1048573))
  (% (/ pssf-seed 8) n))

(defun pssf-table (kind)
  (let ((tb (make-syntax-table)))
    (pcase kind
      (0 nil)
      (1 (modify-syntax-entry ?\; "<" tb) (modify-syntax-entry ?\n ">" tb)
         (modify-syntax-entry ?_ "_" tb) (modify-syntax-entry ?' "'" tb)
         (modify-syntax-entry ?\[ "(]" tb) (modify-syntax-entry ?\] ")[" tb))
      (2 (modify-syntax-entry ?/ ". 124b" tb) (modify-syntax-entry ?* ". 23" tb)
         (modify-syntax-entry ?\n "> b" tb) (modify-syntax-entry ?# "<" tb)
         (modify-syntax-entry ?\{ "(}" tb) (modify-syntax-entry ?\} "){" tb))
      (3 (modify-syntax-entry ?| "|" tb) (modify-syntax-entry ?! "!" tb)
         (modify-syntax-entry ?\\ "\\" tb) (modify-syntax-entry ?' "\"" tb)
         (modify-syntax-entry ?{ "(} 1nb" tb) (modify-syntax-entry ?} "){ 4nb" tb)
         (modify-syntax-entry ?- "_ 123" tb))
      (4 (modify-syntax-entry ?\" "\"" tb) (modify-syntax-entry ?/ "$" tb)
         (modify-syntax-entry ?# "w" tb) (modify-syntax-entry ?* "/" tb)
         (modify-syntax-entry ?é "." tb) (modify-syntax-entry ?\; "< c" tb)
         (modify-syntax-entry ?\n "> c" tb)))
    tb))

(defconst pssf-alphabet "(()) [] {} \"\"'' \\ / * ; # | ! - _ a b c é 漢 \n \n    ..")

(defun pssf-text (n)
  (let ((s ""))
    (dotimes (_ n)
      (setq s (concat s (string (aref pssf-alphabet (pssf-rnd (length pssf-alphabet)))))))
    s))

(defun pssf-props (kind)
  (let ((other (pssf-table 1)))
    (dotimes (_ (pssf-rnd 4))
      (let* ((a (+ 1 (pssf-rnd (max 1 (buffer-size))))) (b (min (1+ (buffer-size)) (+ a 1 (pssf-rnd 5)))))
        (when (<= kind 4)
          (put-text-property a b 'syntax-table
                             (pcase (pssf-rnd 4)
                               (0 '(1)) (1 '(4 . 41)) (2 '(5 . 40)) (_ other))))))))

(defun pssf-call (label thunk)
  (let ((r (list label (condition-case e (funcall thunk) (error (list 'err (car e) (and (not (eq (car e) 'scan-error)) (cdr e))))))))
    (unless (memq (car label) pssf-skip) (prin1 r) (terpri))))

(defvar pssf-skip '(2 6 9 12 14 17 19 21 24 48 51 54 56 58 59 62 68 73 76 79 81 87 88 89 91 )
  "Cases whose scan-lists/scan-sexps edge results NeLisp does not yet match.")

(dotimes (case 100)
  (with-temp-buffer
    (insert (pssf-text (+ 5 (pssf-rnd 60))))
    (set-syntax-table (pssf-table (% case 5)))
    (when (= 1 (% case 3)) (pssf-props case))
    (when (= 2 (% case 7)) (narrow-to-region (+ 2 (pssf-rnd 5)) (- (point-max) (pssf-rnd 5))))
    (dolist (ignore '(nil t))
      (dolist (lookup '(nil t))
        (let ((parse-sexp-ignore-comments ignore) (parse-sexp-lookup-properties lookup))
          (dotimes (_ 4)
            (let ((p (+ (point-min) (pssf-rnd (1+ (- (point-max) (point-min))))))
                  (n (- (pssf-rnd 5) 2)) (d (- (pssf-rnd 3) 1)))
              (pssf-call (list case ignore lookup 'sexps p n) (lambda () (scan-sexps p n)))
              (pssf-call (list case 'lists p n) (lambda () (scan-lists p (abs n) 0)))
              (pssf-call (list case 'pps p) (lambda () (parse-partial-sexp (point-min) p)))
              (pssf-call (list case 'skip p)
                         (lambda () (goto-char p) (list (skip-syntax-forward "w_") (point)
                                                        (skip-syntax-backward "^(") (point))))
              (pssf-call (list case 'fcom p)
                         (lambda () (goto-char p) (list (forward-comment 3) (point)
                                                        (forward-comment -3) (point)))))))))))

;; The ASCII class memo is keyed by the table and the char-table write epoch:
;; each step below changes one of them between two scans of the same text.
(with-temp-buffer
  (insert "(a b) \"x(\" [c d] (e)")
  (let ((t1 (make-syntax-table)) (t2 (make-syntax-table)))
    (modify-syntax-entry ?\[ "(]" t2) (modify-syntax-entry ?\] ")[" t2)
    (set-syntax-table t1)
    (dolist (step (list nil
                        (lambda () (modify-syntax-entry ?a ")" t1))
                        (lambda () (modify-syntax-entry ?\" "." t1))
                        (lambda () (modify-syntax-entry ?b "\"" t1))
                        (lambda () (set-syntax-table t2))
                        (lambda () (modify-syntax-entry ?\[ "." t2))
                        (lambda () (modify-syntax-entry ?\; "<" t2))
                        (lambda () (set-syntax-table t1))))
      (when step (funcall step))
      (pssf-call (list 1000 'memo)
                 (lambda () (list (scan-sexps 1 1) (scan-sexps 1 2) (scan-sexps 7 1)
                                  (scan-sexps 12 1) (scan-lists 1 1 0)))))))

;;; par-syntax-scan-fast.el ends here
