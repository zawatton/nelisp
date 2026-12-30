;;; nelisp-skip-chars-leaf-test.el --- native skip_chars on a memory model -*- lexical-binding: t; -*-

;; `nl_skip_chars' (lisp/nelisp-cc-fx-call-primitives.el) runs in the host on a
;; model of the gap buffer record; its answers are compared with the host
;; `skip-chars-forward' and `-backward' for the specs and texts of
;; test/par-skip-chars-all.el.

(require 'nelisp-test-lowered-source)
(require 'ert)
(require 'cl-lib)
(require 'nelisp-standalone-build)
(require 'nelisp-cc-fx-call-primitives)
(require 'nelisp-directcall-test)

(load (expand-file-name "nelisp-skip-chars-leaf-data.el"
                        (file-name-directory (or load-file-name buffer-file-name)))
      nil t)

(defconst nsk--functions
  '(nl_gb_ascii_p nl_gb_dec nl_gb_skip_ascii_span nl_gb_skip_ascii_back
    nl_sk_class_bit nl_sk_class_end nl_sk_class_name nl_sk_char nl_sk_add
    nl_sk_lead nl_sk_leading nl_sk_walk nl_sk_fixed_classes nl_sk_match
    nl_sk_scan nl_skip_chars))

(defvar nsk--bytes nil "Address -> byte.")
(defvar nsk--words nil "Address -> word.")
(defvar nsk--next 0)
(defvar nsk--strings nil "Spec word -> (ADDR LEN UNIBYTE).")
(defvar nsk--byte-of nil "Character index -> byte index of the current text.")

(defun nsk--read8 (p i)
  (or (gethash (+ p i) nsk--bytes)
      (let ((w (gethash (logand (+ p i) -8) nsk--words)))
        (if w (logand (ash w (* -8 (logand (+ p i) 7))) 255) 0))))
(defun nsk--read64 (p i)
  (or (gethash (+ p i) nsk--words)
      (let ((w 0))
        (dotimes (k 8 w) (setq w (logior w (ash (nsk--read8 (+ p i) k) (* 8 k))))))))

(defun nsk--bytes-of (string)
  "The bytes the runtime holds for STRING: raw bytes of a multibyte one as C0/C1."
  (if (not (multibyte-string-p string))
      (append string nil)
    (apply #'nconc
           (mapcar (lambda (c)
                     (if (>= c #x3fff80)
                         (list (+ 192 (logand (ash (- c #x3fff80) -6) 1))
                               (+ 128 (logand c 63)))
                       (append (encode-coding-string (string c) 'utf-8) nil)))
                   string))))

(defun nsk--store (addr string)
  "Write the bytes of STRING at ADDR; return their number."
  (let ((i 0))
    (dolist (byte (nsk--bytes-of string) i)
      (puthash (+ addr i) byte nsk--bytes)
      (setq i (1+ i)))))

(defun nsk--syntax-code (_table c _env)
  (pcase (char-syntax c) (?\s 0) (?w 2) (_ 1)))

(defun nsk--posix (c mask _fold _syntax _canon _casetbl _env)
  "The host's answer for the class bits MASK and the character C."
  (if (cl-some (lambda (entry)
                 (and (/= 0 (logand mask (car entry)))
                      (let ((case-fold-search nil))
                        (string-match-p (cdr entry) (string c)))))
               '((1 . "[[:alpha:]]") (2 . "[[:alnum:]]") (4 . "[[:word:]]")
                 (8 . "[[:upper:]]") (16 . "[[:lower:]]") (32 . "[[:space:]]")
                 (64 . "[[:punct:]]") (512 . "[[:graph:]]") (1024 . "[[:print:]]")
                 (2048 . "[[:blank:]]")))
      1 0))

(defmacro nsk--with (&rest body)
  `(let ((nsk--bytes (make-hash-table :test #'eql))
         (nsk--words (make-hash-table :test #'eql))
         (nsk--strings (make-hash-table :test #'eql))
         (nsk--next 100000))
     (cl-letf* (((symbol-function 'ptr-read-u8) #'nsk--read8)
                ((symbol-function 'ptr-read-u64) #'nsk--read64)
                ((symbol-function 'ptr-write-u64)
                 (lambda (p i v) (puthash (+ p i) v nsk--words)))
                ((symbol-function 'alloc-bytes)
                 (lambda (n _a) (prog1 nsk--next (setq nsk--next (+ nsk--next n 64)))))
                ((symbol-function 'wf_dirty_escape) #'ignore)
                ((symbol-function 'm5_string_tag_p) (lambda (tag) (if (memq tag '(5 14)) 1 0)))
                ((symbol-function 'm5_unibyte_tag_p) (lambda (tag) (if (= tag 14) 1 0)))
                ((symbol-function 'nl_val_tag)
                 (lambda (w) (let ((s (gethash w nsk--strings)))
                               (cond ((null s) 0) ((nth 2 s) 14) (t 5)))))
                ((symbol-function 'nl_bi_strptr) (lambda (w) (car (gethash w nsk--strings))))
                ((symbol-function 'm5_strlen) (lambda (w) (nth 1 (gethash w nsk--strings))))
                ((symbol-function 'nl_la_symbols) (lambda (_) 1))
                ((symbol-function 'nl_rx_syntax_table) (lambda (_) 99))
                ((symbol-function 'nl_la_value) (lambda (_ _) 5))
                ((symbol-function 'nl_la_fold_ok) (lambda (_ _) 1))
                ((symbol-function 'nl_sk_case_table) (lambda (_) 77))
                ((symbol-function 'nl_rxbuf_bound_word) #'identity)
                ((symbol-function 'nl_gb_ok) (lambda (r) (- (nsk--read64 r 24) 4)))
                ((symbol-function 'nl_gb_c2b) (lambda (_r _d pos) (aref nsk--byte-of pos)))
                ((symbol-function 'nk_chars_syntax_code) #'nsk--syntax-code)
                ((symbol-function 'nk_chars_posix) #'nsk--posix))
       (dolist (name nsk--functions)
         (let ((def (ndc--find name (cdr nelisp-cc-fx-call-primitives--source))))
           (fset name (eval (ndc--host (cons 'lambda (cddr def))) t))))
       (unwind-protect (progn ,@body)
         (dolist (name nsk--functions) (fmakunbound name))))))

(defun nsk--fix (n) (+ (ash n 2) 1))

(defun nsk--spec (spec)
  "Register the string SPEC in the model; return its word."
  (let* ((word (+ 700000 (* 8 (hash-table-count nsk--strings))))
         (addr (+ 800000 (* 256 (hash-table-count nsk--strings))))
         (len (nsk--store addr spec)))
    (puthash word (list addr len (not (multibyte-string-p spec))) nsk--strings)
    word))

(defun nsk--run (spec-word lim back)
  "Run `nl_skip_chars' on the current buffer; move point; return the distance."
  (let* ((bytes 0) (gap 0) (gbyte 0)
         (all (save-restriction (widen) (buffer-substring-no-properties (point-min) (point-max))))
         (len (length all)) (cap 0) (data 400000) (s 300000) (r 200000) (b 200006))
    (setq gap (/ len 2)
          nsk--byte-of (make-vector (1+ len) 0))
    (dotimes (i len)
      (aset nsk--byte-of i bytes)
      (setq bytes (+ bytes (length (nsk--bytes-of (substring all i (1+ i)))))))
    (aset nsk--byte-of len bytes)
    (unless enable-multibyte-characters (setq bytes len))
    (setq gbyte (aref nsk--byte-of gap) cap (+ bytes 16))
    (clrhash nsk--words)
    (nsk--store data (substring all 0 gap))
    (nsk--store (+ data gbyte (- cap bytes)) (substring all gap))
    (let ((set (lambda (at v) (puthash (+ r at) v nsk--words))))
      (funcall set 24 (+ s 4))
      (funcall set 32 (if enable-multibyte-characters 3 7))
      (funcall set 64 (if (= (point-min) 1) 3 (nsk--fix (point-min))))
      (funcall set 72 (if (= (point-max) (1+ len)) 3 (nsk--fix (point-max))))
      (funcall set 104 (if (= (point) (1+ gap)) 3 (nsk--fix (point))))
      (funcall set 112 (nsk--fix gap))
      (funcall set 120 (nsk--fix len))
      (funcall set 144 (nsk--fix gbyte))
      (funcall set 152 (nsk--fix bytes)))
    (puthash s cap nsk--words)
    (puthash (+ s 24) data nsk--words)
    (setq nsk--next 100000)
    (let ((resw 500000))
      (if (/= 0 (nl_skip_chars 0 b spec-word (if lim (nsk--fix lim) 3) resw (if back 1 0)))
          'declined
        (let ((moved (ash (gethash resw nsk--words) -2))
              (pend (gethash (+ r 104) nsk--words)))
          (goto-char (if (= pend 3) (1+ gap) (ash pend -2)))
          moved)))))

(defun nsk--differences (spec narrow)
  "The starts, limits and directions for which the model differs from the host."
  (when narrow (narrow-to-region (+ (point-min) 3) (- (point-max) 4)))
  (let ((lo (point-min)) (hi (point-max)) (word (nsk--spec spec)) bad)
    (dolist (back '(nil t))
      (dolist (start (list lo (+ lo 2) (+ lo (/ (- hi lo) 2)) hi))
        (dolist (limit (list nil (- hi 5) (+ lo 4) 0))
          (goto-char (max lo (min hi start)))
          (let* ((from (point))
                 (expected (condition-case nil
                               (if back (skip-chars-backward spec limit)
                                 (skip-chars-forward spec limit))
                             (error 'error)))
                 (end (point))
                 got)
            (goto-char from)
            (setq got (nsk--run word limit back))
            (unless (if (eq expected 'error) (eq got 'declined)
                      (and (equal got expected) (= (point) end)))
              (push (list start limit back expected got) bad))))))
    (widen)
    bad))

(ert-deftest nsk-skip-chars-matches-the-host ()
  (nsk--with
   (let (failures (cases 0))
     (dolist (entry (par-sc-texts))
       (let ((buffer (par-sc-buffer (car entry) (cdr entry))))
         (dolist (narrow '(nil t))
           (let ((s 0))
             (dolist (spec (par-sc-specs))
               (with-current-buffer buffer
                 (cl-incf cases)
                 (let ((bad (nsk--differences spec narrow)))
                   (when bad (push (list (car entry) narrow s spec (car (last bad))) failures))))
               (cl-incf s))))
         (kill-buffer buffer)))
     (should (> cases 800))
     (should-not (last failures 5)))))

;; `nl_skip_w' hands the caller's own argument list to the Lisp references
;; `nelisp--motion-skip-forward' and `-backward', so a call of one argument
;; that the native scan declines has to reach them as it is.  The references
;; run here on the host buffer.
(defun nsk--prelude-defuns (names)
  "The definitions of NAMES in the standalone prelude."
  (with-temp-buffer
    (insert-file-contents
     (expand-file-name "../scripts/nelisp-stdlib-prelude.el"
                       (file-name-directory (locate-library "nelisp-skip-chars-leaf-test"))))
    (mapcar (lambda (name)
              (goto-char (point-min))
              (re-search-forward (format "^(defun %s " name))
              (goto-char (match-beginning 0))
              (read (current-buffer)))
            names)))

(defvar nelisp--current-buffer)

(defun nsk--outcome (function arguments)
  (goto-char (point-min))
  (list (condition-case err (apply function arguments)
          (error (list (car err) (cdr err))))
        (point)))

(ert-deftest nsk-skip-reference-takes-one-argument ()
  (let ((names '(nelisp--motion-parse-skip-spec nelisp--motion-charset-member-p
                 nelisp--motion-skip-table nelisp--motion-skip-limit
                 nelisp--motion-skip-forward nelisp--motion-skip-backward)))
    (cl-letf (((symbol-function 'nelisp-point) (lambda (_) (point)))
              ((symbol-function 'nelisp-point-min) (lambda (_) (point-min)))
              ((symbol-function 'nelisp-point-max) (lambda (_) (point-max)))
              ((symbol-function 'nelisp-goto-char) (lambda (p _) (goto-char p)))
              ((symbol-function 'nelisp-buffer-substring)
               (lambda (s e _) (buffer-substring-no-properties s e)))
              ((symbol-function 'nelisp-buffer-unibyte)
               (lambda (_) (not enable-multibyte-characters)))
              ((symbol-function 'nelisp--check-string)
               (lambda (x) (unless (stringp x) (signal 'wrong-type-argument (list 'stringp x))))))
      (dolist (form (nsk--prelude-defuns names))
        (eval form t))
      (unwind-protect
          (with-temp-buffer
            (insert "abc 123")
            (let ((nelisp--current-buffer (current-buffer)))
              (dolist (spec (list 5 "[:foo:]" "a-c" "^ "))
                (should (equal (nsk--outcome #'nelisp--motion-skip-forward (list spec))
                               (nsk--outcome #'skip-chars-forward (list spec)))))))
        (mapc #'fmakunbound names)))))

(provide 'nelisp-skip-chars-leaf-test)
;;; nelisp-skip-chars-leaf-test.el ends here
