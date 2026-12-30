;;; nelisp-forward-word-leaf-test.el --- host model of the native forward-word scan -*- lexical-binding: t; -*-

;; `nl_fw_scan' (lisp/nelisp-cc-fx-call-primitives.el) is GNU scan_words for ASCII text: explicit
;; user instruction, and GNU implements it in C (syntax.c Fforward_word/scan_words).  Its body is
;; evaluated here on the host against a memory table, with the text and syntax stubs replaced by
;; host functions, and compared with host Emacs's own `forward-word' over many texts, points,
;; counts and narrowings (point written back and the value word).

(require 'nelisp-test-lowered-source)
(require 'ert)
(require 'cl-lib)
(require 'nelisp-cc-fx-call-primitives)

(defconst nfw--test-dir (file-name-directory (or load-file-name buffer-file-name default-directory)))
(defvar nfw--mem nil)
(defvar nfw--text "")
(defvar nfw--dirty 0)
(defvar nfw--ft-nil t "Non-nil: the boundary-table lookup answers nil (word 3); else declines (0).")

(defun nfw--defun (name)
  (let ((form (cl-find-if (lambda (f) (and (consp f) (eq (car f) 'defun) (eq (cadr f) name)))
                          (cdr nelisp-cc-fx-call-primitives--source))))
    (or form (error "no defun %s" name))))

(defmacro nfw--with (&rest body)
  `(progn
     (cl-letf* (((symbol-function 'ptr-read-u64) (lambda (p i) (gethash (+ p i) nfw--mem 0)))
                ((symbol-function 'ptr-write-u64) (lambda (p i v) (puthash (+ p i) v nfw--mem)))
                ((symbol-function 'shl) (lambda (x n) (ash x n)))
                ((symbol-function 'sar) (lambda (x n) (ash x (- n))))
                ((symbol-function 'wf_dirty_escape) (lambda () (cl-incf nfw--dirty))) ; renamed by 475bf5cb3
                ((symbol-function 'nl_gb_at) (lambda (_r _d i) (aref nfw--text i)))
                ((symbol-function 'nl_lct_owner_contents) (lambda (_t _e) 0))
                ((symbol-function 'nl_lct_owner_ref) (lambda (_t _c _e) (if nfw--ft-nil 3 0)))
                ((symbol-function 'nl_fw_cls)
                 (lambda (_t _k c _e) (if (eq (char-syntax c) ?w) 1 0))))
       ,@body)))

(defmacro seq (&rest forms) (cons 'progn forms))

(defun nfw--b (x) (if x 1 0))

(defun nfw--xform (f)
  "The DSL form F as host Lisp: comparisons answer 1/0 and `if'/`while' test for non-zero."
  (cond
   ((not (consp f)) f)
   ((memq (car f) '(= /= < > <= >=)) (list 'nfw--b (cons (car f) (mapcar #'nfw--xform (cdr f)))))
   ((eq (car f) 'if)
    `(if (/= 0 ,(nfw--xform (cadr f))) ,@(mapcar #'nfw--xform (cddr f))))
   ((eq (car f) 'while)
    `(while (/= 0 ,(nfw--xform (cadr f))) ,@(mapcar #'nfw--xform (cddr f))))
   ((eq (car f) 'let*)
    `(let* ,(mapcar (lambda (b) (list (car b) (nfw--xform (cadr b)))) (cadr f))
       ,@(mapcar #'nfw--xform (cddr f))))
   (t (cons (car f) (mapcar #'nfw--xform (cdr f))))))

(eval (nfw--xform (nfw--defun 'nl_fw_scan)) t)

(defun nfw--run (text pt lo hi cnt ft)
  "Run `nl_fw_scan' on TEXT: (POINT . VALUE-WORD), or `decline'."
  (setq nfw--mem (make-hash-table :test #'eql) nfw--text text nfw--dirty 0)
  (let ((out 100) (r 1000) (resw 2000))
    (puthash (+ out 0) 1 nfw--mem) (puthash (+ out 8) (if ft 1 0) nfw--mem)
    (puthash (+ out 16) (1- (length text)) nfw--mem)
    (puthash (+ out 24) pt nfw--mem) (puthash (+ out 32) lo nfw--mem)
    (puthash (+ out 40) hi nfw--mem) (puthash (+ out 48) cnt nfw--mem)
    (puthash (+ r 104) 7 nfw--mem)
    (nfw--with
     (let ((rc (nl_fw_scan r 3000 0 resw out)))
       (if (/= rc 0) 'decline
         (let ((pw (gethash (+ r 104) nfw--mem)))
           (cons (if (= pw 3) (1+ (gethash (+ out 16) nfw--mem)) (ash pw -2))
                 (gethash resw nfw--mem))))))))

(defun nfw--host (text pt lo hi cnt)
  (with-temp-buffer
    (insert text)
    (narrow-to-region lo hi)
    (goto-char pt)
    (let ((v (forward-word cnt)))
      (cons (point) (if v 7 3)))))

(ert-deftest nfw-scan-matches-host ()
  (let ((texts '("" "a" "foo bar" "  foo  bar_baz-qux 12 ab\nxy\tz  " "..." "foo" "a b c d e f"))
        (n 0))
    (dolist (text texts)
      (let ((len (length text)))
        (dolist (lo (number-sequence 1 (1+ len)))
          (dolist (hi (number-sequence lo (1+ len)))
            (dolist (pt (number-sequence lo hi))
              (dolist (cnt '(0 1 -1 2 -2 3 -3 7 -7 100 -100))
                (let ((want (nfw--host text pt lo hi cnt))
                      (got (nfw--run text pt lo hi cnt nil)))
                  (cl-incf n)
                  (should (equal want got)))))))))
    (should (> n 1000))))

(ert-deftest nfw-scan-declines ()
  ;; a non-ASCII character looked at, an unknown entry, a non-nil boundary-table entry
  (should (eq 'decline (nfw--run "abあc" 1 1 5 1 nil)))
  (let ((nfw--ft-nil nil))
    (should (eq 'decline (nfw--run "ab cd" 1 1 6 1 t)))))

(ert-deftest nfw-scan-boundary-table-nil-entries-pass ()
  ;; table present, every entry nil: same result as without
  (should (equal (nfw--run "ab cd" 1 1 6 2 nil) (nfw--run "ab cd" 1 1 6 2 t))))

;; The gate variables: the symbol vector the wrapper passes must name, in order, what the
;; by-name route spells out, and the gated decision must treat void, nil and other values alike.

(defun nfw--gate-vector ()
  "The value of `emacs-edit--forward-word-gate' as written in its source file."
  (with-temp-buffer
    (insert-file-contents
     (expand-file-name "../packages/emacs-lib-core/src/emacs-edit-builtins.el" nfw--test-dir))
    (re-search-forward "^(defconst emacs-edit--forward-word-gate")
    (goto-char (match-beginning 0))
    (nth 2 (read (current-buffer)))))

(eval (nfw--xform (nfw--defun 'nl_fw_gate)) t)

(defun nfw--gate-name (k)
  "The variable name `nl_fw_gate' builds for gate K."
  (setq nfw--mem (make-hash-table :test #'eql))
  (cl-letf (((symbol-function 'ptr-write-u64) (lambda (p i v) (puthash (+ p i) v nfw--mem) 0))
            ((symbol-function 'nl_alloc_symbol)
             (lambda (buf n _view)
               (puthash 'name
                        (apply #'string
                               (cl-loop for i below n
                                        collect (logand (ash (gethash (+ buf (* 8 (/ i 8))) nfw--mem 0)
                                                             (* -8 (% i 8)))
                                                        255)))
                        nfw--mem)
               0))
            ((symbol-function 'nl_sym_find_value_w)
             (lambda (&rest _) (gethash 'name nfw--mem))))
    (nl_fw_gate 0 k 4096)))

(ert-deftest nfw-gate-vector-matches-names ()
  (let ((gate (nfw--gate-vector)))
    (should (= 11 (length gate)))
    (dotimes (k 10)
      (should (equal (nfw--gate-name k) (symbol-name (aref gate k)))))
    (should (eq 'emacs-buffer--state (aref gate 10)))))

(dolist (name '(nl_fw_nilvoid nl_fw_gates nl_fw_clean))
  (eval (nfw--xform (nfw--defun name)) t))

(defun nfw--gates (gate values clean)
  "Run `nl_fw_gates' with gate word GATE, VALUES an alist index -> word, CLEAN 0 or 1."
  (setq nfw--mem (make-hash-table :test #'eql))
  (puthash 100 gate nfw--mem)
  (puthash 108 77 nfw--mem)
  (cl-letf (((symbol-function 'alloc-bytes) (lambda (&rest _) 4096))
            ((symbol-function 'ptr-read-u64) (lambda (p i) (gethash (+ p i) nfw--mem 0)))
            ((symbol-function 'ptr-write-u64) (lambda (p i v) (puthash (+ p i) v nfw--mem) 0))
            ((symbol-function 'nl_fw_read)
             (lambda (_env _gate k _buf) (or (cdr (assq k values)) (if (memq k '(3 6)) 500 3))))
            ((symbol-function 'nl_fw_clean) (lambda (&rest _) clean))
            ((symbol-function 'nl_fw_sepdefault) (lambda (_v) 1))
            ((symbol-function 'nl_fw_owned_tbl) (lambda (_v) 1)))
    (nl_fw_gates 0 100)))

(ert-deftest nfw-gates-void-nil-and-values ()
  (let ((values '((4 . 600))))
    ;; nil (3) and void (2) pass, any other value declines, on both routes
    (dolist (gate '(0 1000))
      (dolist (k '(0 1 8 9))
        (should (= 0 (nfw--gates gate (cons (cons k 2) values) 1)))
        (should (= -3 (nfw--gates gate (cons (cons k 7) values) 1))))
      (should (= 0 (nfw--gates gate (cons '(7 . 2) values) 0))))
    ;; the property flag: always declines by name, only in a dirty buffer through the vector
    (should (= -3 (nfw--gates 0 (cons '(7 . 7) values) 1)))
    (should (= 0 (nfw--gates 1000 (cons '(7 . 7) values) 1)))
    (should (= -3 (nfw--gates 1000 (cons '(7 . 7) values) 0)))))

(defun nfw--clean (overlays props table-ok entry slot)
  "Run `nl_fw_clean': record words OVERLAYS and PROPS, sidecar ENTRY (nil: no entry)."
  (setq nfw--mem (make-hash-table :test #'eql))
  (puthash (+ 1000 56) overlays nfw--mem)
  (puthash (+ 1000 80) props nfw--mem)
  (puthash (+ 2000 48) 0 nfw--mem)
  (puthash (+ 2000 96) 3000 nfw--mem)
  (puthash (+ 3000 16) entry nfw--mem)
  (cl-letf (((symbol-function 'ptr-read-u64) (lambda (p i) (gethash (+ p i) nfw--mem 0)))
            ((symbol-function 'sar) (lambda (x n) (ash x (- n))))
            ((symbol-function 'nl_fw_read) (lambda (&rest _) 9))
            ((symbol-function 'nl_ht_fast_hdr) (lambda (_t) (if table-ok 2000 0)))
            ((symbol-function 'nl_ht_hash) (lambda (&rest _) 0))
            ((symbol-function 'nl_ht_find_index) (lambda (&rest _) (if entry 0 -1)))
            ((symbol-function 'nl_word_payload) #'identity)
            ((symbol-function 'nl_val_tag) (lambda (v) (if (eql v 5000) 12 0)))
            ((symbol-function 'nl_record_slot_word) (lambda (_r _i) slot)))
    (nl_fw_clean 0 0 1006 4096)))

(ert-deftest nfw-clean-checks-both-stores ()
  (should (= 1 (nfw--clean 3 3 t nil 3)))
  (should (= 1 (nfw--clean 3 3 t 5000 3)))
  (should (= 1 (nfw--clean 3 3 t 3 nil)))
  (should (= 0 (nfw--clean 11 3 t nil 3)))
  (should (= 0 (nfw--clean 3 11 t nil 3)))
  (should (= 0 (nfw--clean 3 3 nil nil 3)))
  (should (= 0 (nfw--clean 3 3 t 5000 11)))
  (should (= 0 (nfw--clean 3 3 t 7 3))))

(provide 'nelisp-forward-word-leaf-test)
