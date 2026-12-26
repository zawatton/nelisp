;;; nelisp-move-to-column-leaf-test.el --- native scan_for_column on a model -*- lexical-binding: t; -*-

;; `nl_gb_move_column' (lisp/nelisp-cc-fx-call-primitives.el) runs in the host
;; on the gap buffer model of nelisp-skip-chars-leaf-test.el; its answers are
;; compared with the host `move-to-column' over the texts of
;; test/par-move-to-column-all.el.

(require 'ert)
(require 'cl-lib)
(require 'nelisp-skip-chars-leaf-test)

(with-temp-buffer
  (insert-file-contents
   (expand-file-name "par-move-to-column-all.el"
                     (file-name-directory (or load-file-name buffer-file-name))))
  (goto-char (point-min))
  (search-forward "(defun par-mc-texts")
  (goto-char (match-beginning 0))
  (eval (read (current-buffer)) t))

(defconst nmc--functions
  '(nl_gb_ascii_p nl_gb_dec nl_gb_wide3 nl_gb_char_width nl_gb_move_column
    nl_gb_move_column_scan))

(defconst nmc--nil 3)
(defconst nmc--record 200006)

(defvar nmc--args nil)
(defvar nmc--tables nil "Table word -> char-table.")

(defun nmc--fix (n) (+ (ash n 2) 1))

(defun nmc--setup ()
  "Write the current buffer into the model."
  (let* ((all (save-restriction (widen) (buffer-substring-no-properties (point-min) (point-max))))
         (len (length all)) (gap (/ len 2)) (bytes 0) (data 400000) (s 300000)
         (r (- nmc--record 6)) gbyte cap)
    (setq nsk--byte-of (make-vector (1+ len) 0))
    (dotimes (i len)
      (aset nsk--byte-of i bytes)
      (setq bytes (+ bytes (length (nsk--bytes-of (substring all i (1+ i)))))))
    (aset nsk--byte-of len bytes)
    (unless enable-multibyte-characters (setq bytes len))
    (setq gbyte (aref nsk--byte-of gap) cap (+ bytes 16))
    (clrhash nsk--words)
    (clrhash nsk--bytes)
    (nsk--store data (substring all 0 gap))
    (nsk--store (+ data gbyte (- cap bytes)) (substring all gap))
    (cl-flet ((set-slot (at v) (puthash (+ r at) v nsk--words)))
      (set-slot 24 (+ s 4))
      (set-slot 32 (if enable-multibyte-characters 3 7))
      (set-slot 64 (if (= (point-min) 1) 3 (nmc--fix (point-min))))
      (set-slot 72 (if (= (point-max) (1+ len)) 3 (nmc--fix (point-max))))
      (set-slot 104 (if (= (point) (1+ gap)) 3 (nmc--fix (point))))
      (set-slot 112 (nmc--fix gap))
      (set-slot 120 (nmc--fix len))
      (set-slot 144 (nmc--fix gbyte))
      (set-slot 152 (nmc--fix bytes)))
    (puthash s cap nsk--words)
    (puthash (+ s 24) data nsk--words)
    gap))

(defun nmc--run (goal table)
  "Run the native scan; move point; return the column or `declined'."
  (let* ((gap (nmc--setup))
         (width (if ctl-arrow tab-width (- tab-width))))
    (setq nmc--args (list nmc--record (nmc--fix goal) (nmc--fix width)
                          (if table 900000 nmc--nil) 900008
                          ;; no text properties to read
                          3)
          nmc--tables (list (cons 900000 table) (cons 900008 char-width-table)))
    (let ((value (nl_gb_move_column nmc--args 0)))
      (if (eql value 0) 'declined
        (let ((pend (gethash (+ (- nmc--record 6) 104) nsk--words)))
          (goto-char (if (= pend 3) (1+ gap) (ash pend -2)))
          (ash value -2))))))

(defmacro nmc--with (&rest body)
  `(nsk--with
    (let ((tag (symbol-function 'nl_val_tag)))
      (cl-letf (((symbol-function 'nl_val_tag)
                 (lambda (w) (cond ((< w 910000) (funcall tag w))
                                   ((<= 920000 w 929999) 2)
                                   ((= w 930000) 7)
                                   (t 0))))
                ((symbol-function 'nl_word_payload) (lambda (w) (- w 920000)))
                ((symbol-function 'm5_list_len) (lambda (l _) (length l)))
                ((symbol-function 'wf_arg_word) (lambda (l i) (nth i l)))
                ((symbol-function 'nl_gb_record) #'identity)
                ((symbol-function 'nl_ec_consp) (lambda (x) (if (consp x) 1 0)))
                ((symbol-function 'nl_gb_c2b) (lambda (_r _d pos) (aref nsk--byte-of pos)))
                ((symbol-function 'nl_gb_bol)
                 (lambda (_r _d pos lo)
                   (save-excursion
                     (save-restriction
                       (widen)
                       (goto-char pos)
                       (max lo (line-beginning-position))))))
                ((symbol-function 'nk_chars_table_ref)
                 (lambda (table c _env)
                   (let ((v (aref (cdr (assq table nmc--tables)) c)))
                     (cond ((null v) 910000)
                           ((integerp v) (+ 920000 v))
                           (t 930000))))))
        (dolist (name nmc--functions)
          (let ((def (ndc--find name (cdr nelisp-cc-fx-call-primitives--source))))
            (fset name (eval (ndc--host (cons 'lambda (cddr def))) t))))
        (unwind-protect (progn ,@body)
          (dolist (name nmc--functions) (fmakunbound name)))))))

(ert-deftest nmc-move-to-column-matches-the-host ()
  (nmc--with
   (let (bad (cases 0))
     (dolist (entry (par-mc-texts))
       (dolist (shape '((8 t) (4 t) (1 t) (3 nil) (8 nil)))
         (dolist (narrow '(nil t))
           (with-temp-buffer
             (when (memq (car entry) '(uni uni-ascii)) (set-buffer-multibyte nil))
             (setq tab-width (nth 0 shape) ctl-arrow (nth 1 shape))
             (insert (cdr entry))
             (when narrow (narrow-to-region (+ (point-min) 2) (- (point-max) 3)))
             (dolist (start (list (point-min)
                                  (+ (point-min) (/ (- (point-max) (point-min)) 2))
                                  (point-max)))
               (dolist (goal '(0 1 2 3 4 5 7 8 9 11 13 16 20 40))
                 (goto-char start)
                 (let ((want (list (move-to-column goal) (point))))
                   (goto-char start)
                   (let ((got (list (nmc--run goal nil) (point))))
                     (cl-incf cases)
                     (unless (equal got want)
                       (push (list (car entry) shape narrow start goal want got) bad))))))))))
     (should (> cases 2000))
     (should-not (last bad 5)))))

(ert-deftest nmc-move-to-column-declines-display-entries ()
  (nmc--with
   (let ((table (make-display-table)))
     (aset table ?b (vector ?B ?B))
     (with-temp-buffer
       (insert "aabaa")
       (goto-char 1)
       (should (equal (nmc--run 2 table) 2))
       (goto-char 1)
       (should (eq (nmc--run 4 table) 'declined))
       (should (= (point) 1))))))

(provide 'nelisp-move-to-column-leaf-test)
;;; nelisp-move-to-column-leaf-test.el ends here
