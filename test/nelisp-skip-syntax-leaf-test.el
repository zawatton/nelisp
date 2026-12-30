;;; nelisp-skip-syntax-leaf-test.el --- native skip_syntaxes on a memory model -*- lexical-binding: t; -*-

;; `nl_skip_syntax' (lisp/nelisp-cc-fx-call-primitives.el) runs in the host on
;; the gap buffer model of nelisp-skip-chars-leaf-test.el; its answers are
;; compared with the host `skip-syntax-forward' and `-backward' for the class
;; strings and texts of test/par-skip-syntax-all.el.

(require 'nelisp-test-lowered-source)
(require 'ert)
(require 'cl-lib)
(require 'nelisp-skip-chars-leaf-test)

(defconst nss--directory
  (file-name-directory (or load-file-name buffer-file-name)))

;; That file prints its rows when loaded, so only its texts are read here.
(with-temp-buffer
  (insert-file-contents (expand-file-name "par-skip-syntax-all.el" nss--directory))
  (dolist (name '(par-ss-specs par-ss-texts par-ss-buffer))
    (goto-char (point-min))
    (re-search-forward (format "^(defun %s " name))
    (goto-char (match-beginning 0))
    (eval (read (current-buffer)) t)))

(defconst nss--functions
  '(nl_ss_letter nl_ss_spec nl_ss_member nl_ss_kind nl_ss_ascii_ref nl_ss_match nl_ss_scan
    nl_ss_bounds nl_ss_props nl_ss_ready nl_skip_syntax
    nl_ss_designator nl_ss_char_syntax nl_ss_char_at nl_ss_after))

(defvar nss--values nil "Word -> property value.")

(defun nss--word (value)
  "The word of the property VALUE in the model."
  (if (null value) 3
    (let ((word (+ 950000 (* 8 (hash-table-count nss--values)))))
      (puthash word value nss--values)
      word)))

(defun nss--tag (word)
  (let ((value (gethash word nss--values)))
    (cond ((consp value) 7) ((char-table-p value) 8)
          (value 4) ((= (logand word 3) 1) 2)
          ((gethash word nsk--strings) (if (nth 2 (gethash word nsk--strings)) 14 5))
          (t 0))))

(defun nss--code (table c _env)
  (let ((entry (aref (if (= table 99) (syntax-table) (gethash table nss--values)) c)))
    (if (consp entry) (logand (car entry) 255) 0)))

;; `ndc--host' leaves the operands of `or' and `and' as they are, but a 0 there
;; is false in native code.
(defun nss--host (form)
  "Adapt FORM like `ndc--host', with 0 false in `or' and `and' as well."
  (cl-labels ((walk (x)
                (cond ((atom x) x)
                      ((memq (car x) '(or and))
                       (cons (car x) (mapcar (lambda (y) `(ndc--truth ,(walk y))) (cdr x))))
                      (t (mapcar #'walk x)))))
    (walk (ndc--host form))))

(defmacro nss--with (&rest body)
  `(nsk--with
    (let ((nss--values (make-hash-table :test #'eql)))
      (cl-letf (((symbol-function 'nl_val_tag) #'nss--tag)
                ((symbol-function 'nk_chars_syntax_code) #'nss--code)
                ((symbol-function 'bf_nemacs_char_table_owned_vector_p) (lambda (_) 0))
                ((symbol-function 'nl_word_payload) (lambda (word) (ash word -2)))
                ((symbol-function 'nk_chars_table_ref)
                 (lambda (table c _env)
                   (nss--word (aref (if (= table 99) (syntax-table) (gethash table nss--values)) c))))
                ((symbol-function 'nl_rx_syntax_table_kind) (lambda (_) 2))
                ((symbol-function 'nl_rx_default_syntax) (lambda (_) 3))
                ((symbol-function 'nl_rx_syntax_aliases) (lambda (_) 3))
                ((symbol-function 'nl_la_bound) (lambda (_ _) 1))
                ((symbol-function 'nl_la_value)
                 (lambda (_ i) (if (and (= i 18) parse-sexp-lookup-properties) 7 3)))
                ((symbol-function 'nl_tp_vec_len) (lambda (_) 6))
                ((symbol-function 'nl_tp_slot) (lambda (_ _) (nsk--read64 200000 120)))
                ((symbol-function 'nl_cons_car_word)
                 (lambda (w) (let ((x (car (gethash w nss--values))))
                               (if (integerp x) (nsk--fix x) 3))))
                ((symbol-function 'nl_syntax_override_at)
                 (lambda (_root pos _defaults _env _memo)
                   (nss--word (get-text-property (1+ pos) 'syntax-table))))
                ((symbol-function 'nl_skip_chars)
                 (lambda (env b spec lim resw back)
                   (puthash (+ b -6 80) 960006 nsk--words)
                   (nl_skip_syntax env b spec lim resw back))))
        (dolist (name nss--functions)
          (let ((def (ndc--find name (cdr nelisp-cc-fx-call-primitives--source))))
            (fset name (eval (nss--host (cons 'lambda (cddr def))) t))))
        (unwind-protect (progn ,@body)
          (mapc #'fmakunbound nss--functions))))))

(defun nss--differences (spec narrow)
  "The starts, limits and directions for which the model differs from the host."
  (when (and narrow (> (buffer-size) 8))
    (narrow-to-region (+ (point-min) 3) (- (point-max) 4)))
  (let ((lo (point-min)) (hi (point-max)) (word (nsk--spec spec)) bad)
    (dolist (back '(nil t))
      (dolist (start (list lo (+ lo 2) (+ lo (/ (- hi lo) 2)) hi))
        (dolist (limit (list nil (- hi 5) (+ lo 4) 0))
          (goto-char (max lo (min hi start)))
          (let* ((from (point))
                 (expected (if back (skip-syntax-backward spec limit)
                             (skip-syntax-forward spec limit)))
                 (end (point))
                 got)
            (goto-char from)
            (setq got (nsk--run word limit back))
            (unless (and (equal got expected) (= (point) end))
              (push (list start limit back expected got) bad))))))
    (widen)
    bad))

(ert-deftest nss-skip-syntax-matches-the-host ()
  (nss--with
   (let (failures (cases 0))
     (dolist (entry (par-ss-texts))
       (let ((buffer (par-ss-buffer (car entry) (cdr entry))))
         (dolist (narrow '(nil t))
           (let ((s 0))
             (dolist (spec (par-ss-specs))
               (with-current-buffer buffer
                 (cl-incf cases)
                 (let ((bad (nss--differences spec narrow)))
                   (when bad (push (list (car entry) narrow s spec (car (last bad))) failures))))
               (cl-incf s))))
         (kill-buffer buffer)))
     (should (> cases 1300))
     (should-not (last failures 5)))))

(ert-deftest nss-ascii-parents-are-validated-once-per-scan ()
  (nss--with
   (let* ((child (nss--word 'child))
          (parent (nss--word 'parent))
          (replacement (nss--word 'replacement))
          (word (nss--word '(2)))
          (punct (nss--word '(1)))
          (child-slots (make-vector 128 3))
          (parent-slots (make-vector 128 word))
          (replacement-slots (make-vector 128 punct))
          (current-parent parent)
          (reads 0)
          (ctx (alloc-bytes 360 8)))
     (cl-letf (((symbol-function 'bf_nemacs_char_table_owned_vector_p)
                (lambda (_) 1))
               ((symbol-function 'nl_lct_owner_state)
                (lambda (table) (cl-incf reads) table))
               ((symbol-function 'nl_record_slot_word) (lambda (state _) state))
               ((symbol-function 'nl_lct_node_contents) (lambda (node _ _) node))
               ((symbol-function 'nl_vector_slot_word)
                (lambda (table slot)
                  (pcase slot
                    (2 3)
                    (3 (if (= table child) current-parent 3))
                    (_ (aref (cond ((= table child) child-slots)
                                   ((= table parent) parent-slots)
                                   (t replacement-slots)) slot))))))
       (ptr-write-u64 ctx 96 0)
       (should (= (nl_ss_ascii_ref ctx child ?a 0 0) word))
       (should (= (nl_ss_ascii_ref ctx child ?b 0 0) word))
       (should (= reads 2))
       (aset child-slots ?a punct)
       (aset parent-slots ?b punct)
       (ptr-write-u64 ctx 96 0)
       (should (= (nl_ss_ascii_ref ctx child ?a 0 0) punct))
       (should (= (nl_ss_ascii_ref ctx child ?b 0 0) punct))
       (setq current-parent replacement)
       (ptr-write-u64 ctx 96 0)
       (should (= (nl_ss_ascii_ref ctx child ?c 0 0) punct))))))

;; Before the scan enters text that `syntax-propertize-function' has not seen,
;; the leaf leaves everything to the Lisp reference.
(ert-deftest nss-unpropertized-text-is-declined ()
  (nss--with
   (with-temp-buffer
     (insert "abcdefgh ij")
     (let* ((parse-sexp-lookup-properties t)
            (done 4)
            (word (nsk--spec "w"))
            (at (lambda (start limit back)
                  (goto-char start)
                  (nsk--run word limit back))))
       (cl-letf (((symbol-function 'nl_la_value)
                  (lambda (_ i) (pcase i (18 7) (19 11) (20 (nsk--fix done)) (_ 3)))))
         (should (eq (funcall at 1 nil nil) 'declined))
         (should (= (point) 1))
         (should (eql (funcall at 1 3 nil) 2))
         (should (eq (funcall at 4 nil nil) 'declined))
         (should (eq (funcall at 6 nil t) 'declined))
         (should (eql (funcall at 3 nil t) -2))
         (setq done 12)
         (should (eql (funcall at 1 nil nil) 8)))))))

(ert-deftest nss-designators-match-the-host ()
  (nss--with
   (dotimes (b 256)
     (let ((class (nl_ss_letter b))
           (host (with-temp-buffer
                   (insert "x")
                   (let ((table (make-syntax-table)))
                     (cl-loop for code below 16
                              do (aset table ?x (list code))
                              when (progn (set-syntax-table table) (goto-char 1)
                                          (= 1 (skip-syntax-forward
                                                (concat "a" (unibyte-string b)))))
                              return code)))))
       (should (= class (or host 16)))))))

;; `syntax-after' of every position, through the same buffer model.
(ert-deftest nss-syntax-after-matches-the-host ()
  (nss--with
   (let (failures (cases 0))
     (dolist (entry (par-ss-texts))
       (let ((buffer (par-ss-buffer (car entry) (cdr entry))))
         (with-current-buffer buffer
           (dolist (narrow '(nil t))
             (when (and narrow (> (buffer-size) 8))
               (narrow-to-region 4 (- (point-max) 4)))
             (dotimes (i (+ 4 (buffer-size)))
               (let* ((pos (1- i)) got
                      (want (condition-case nil (syntax-after pos) (error 'declined))))
                 (cl-letf (((symbol-function 'nl_skip_chars)
                            (lambda (env b _spec _lim resw _back)
                              (puthash (+ b -6 80) 960006 nsk--words)
                              (puthash (+ b -6 56) 3 nsk--words)
                              (let ((r (nl_ss_after env b (nsk--fix pos) resw)))
                                (setq got (if (= r 0)
                                              (let ((w (gethash resw nsk--words)))
                                                (if (= w 3) nil (gethash w nss--values)))
                                            'declined))
                                -3))))
                   (nsk--run 0 nil nil))
                 (cl-incf cases)
                 (unless (equal got want)
                   (push (list (car entry) narrow pos want got) failures))))
             (widen)))
         (kill-buffer buffer)))
     (should (> cases 500))
     ;; The leaf leaves a property that is no descriptor to Lisp; there GNU
     ;; signals.
     (should-not (last failures 5)))))

(ert-deftest nss-char-syntax-matches-the-host ()
  (nss--with
   (dolist (multibyte '(t nil))
     (with-temp-buffer
       (set-buffer-multibyte multibyte)
       (let ((table (make-syntax-table)) (resw 500000) (b 200006))
         (modify-syntax-entry #xe9 "$" table)
         (modify-syntax-entry #x3fffe9 "/" table)
         (dotimes (class 16)
           (aset table (+ ?a class) (list class)))
         (set-syntax-table table)
         (puthash (+ b -6 32) (if multibyte 3 7) nsk--words)
         (dolist (c (append (number-sequence 0 255)
                            (and multibyte '(#x3042 #x4e00 #x3fffe9 #x3fffff))))
           (should (= 0 (nl_ss_char_syntax (nsk--fix c) resw b 0)))
           (should (= (nsk--fix (char-syntax c)) (gethash resw nsk--words))))
         (dolist (w (list 3 7 (nsk--fix -1) (nsk--fix #x400000)))
           (should (= -3 (nl_ss_char_syntax w resw b 0)))))))))

(provide 'nelisp-skip-syntax-leaf-test)
;;; nelisp-skip-syntax-leaf-test.el ends here
