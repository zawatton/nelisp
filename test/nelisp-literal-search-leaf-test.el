;;; nelisp-literal-search-leaf-test.el --- native literal search on a model -*- lexical-binding: t; -*-

;; `nl_ls_scan' (lisp/nelisp-cc-fx-call-primitives.el) runs in the host on the
;; gap buffer model of nelisp-move-to-column-leaf-test.el; its value, point and
;; match data are compared with the host `search-forward' and `-backward' over
;; the strings and texts of test/par-literal-search-all.el.

(require 'ert)
(require 'cl-lib)
(require 'nelisp-move-to-column-leaf-test)

(with-temp-buffer
  (insert-file-contents
   (expand-file-name "par-literal-search-all.el"
                     (file-name-directory (or load-file-name buffer-file-name))))
  (dolist (name '("(defun par-ls-strings" "(defun par-ls-texts"))
    (goto-char (point-min))
    (search-forward name)
    (goto-char (match-beginning 0))
    (eval (read (current-buffer)) t)))

(defconst nls--functions
  '(nl_gb_ascii_p nl_ls_plain_p nl_ls_find nl_ls_letters_p nl_ls_scan
    nl_rxbuf_edge nl_rxbuf_point))

(defvar nls--string nil)
(defvar nls--match nil)
(defvar nls--failed nil)
(defvar nls--fold nil)

(defun nls--run (string backward bound noerror count)
  "Run the native scan; answer what the host search would, or `declined'."
  (let* ((gap (nmc--setup))
         (bytes (append (if (multibyte-string-p string)
                            (nsk--bytes-of string)
                          (append string nil))
                        nil))
         (r (- nmc--record 6))
         (nls--string string))
    (setq nls--match nil nls--failed nil)
    (dotimes (i (length bytes)) (puthash (+ 600000 i) (nth i bytes) nsk--bytes))
    (cl-letf (((symbol-function 'nl_bi_strptr) (lambda (_) 600000))
              ((symbol-function 'm5_strlen) (lambda (_) (length bytes))))
      (let ((value (nl_ls_scan 700000
                               (if bound (nmc--fix bound) nmc--nil)
                               (pcase noerror ('nil 3) ('t 7) (_ 11))
                               (if count (nmc--fix count) nmc--nil)
                               backward 0)))
        (if (and (eql value 0) (not nls--failed))
            'declined
          (let ((pend (gethash (+ r 104) nsk--words)))
            (goto-char (if (= pend 3) (1+ gap) (ash pend -2))))
          (list (cond (nls--failed 'search-failed)
                      ((= value 3) nil)
                      (t (ash value -2)))
                (point)
                (and nls--match (1+ (car nls--match)))
                (and nls--match (1+ (cdr nls--match)))))))))

(defmacro nls--with (&rest body)
  `(nmc--with
    (cl-letf (((symbol-function 'nl_la_value)
               (lambda (_env i)
                 (pcase i (1 900100) (3 nmc--record) (4 (if nls--fold 7 3)) (6 3) (_ 3))))
              ((symbol-function 'nl_la_vector_p) (lambda (_) 1))
              ((symbol-function 'nl_la_bound) (lambda (_ _) 1))
              ((symbol-function 'nl_la_fold_ok) (lambda (_ _) 1))
              ((symbol-function 'nl_imm_int) #'nmc--fix)
              ((symbol-function 'wf_dirty_escape) #'ignore)
              ((symbol-function 'm5_unibyte_tag_p)
               (lambda (_) (if (multibyte-string-p nls--string) 0 1)))
              ((symbol-function 'nl_gb_b2c)
               (lambda (_r _d bpos)
                 (let ((i 0)) (while (< (aref nsk--byte-of i) bpos) (cl-incf i)) i)))
              ((symbol-function 'nl_la_publish)
               (lambda (_env found &rest _)
                 (setq nls--match (cons (ash found -31) (logand found 2147483647)))
                 7))
              ((symbol-function 'nl_rx_search_failed)
               (lambda (_) (setq nls--failed t) 0))
              ((symbol-function 'nl_rxbuf_empty)
               (lambda (_r start _env)
                 (setq nls--match (cons start start))
                 (nmc--fix (1+ start)))))
      (dolist (name nls--functions)
        (let ((def (ndc--find name (cdr nelisp-cc-fx-call-primitives--source))))
          (fset name (eval (ndc--host (cons 'lambda (cddr def))) t))))
      (unwind-protect (progn ,@body)
        (dolist (name nls--functions) (fmakunbound name))))))

(ert-deftest nls-literal-search-matches-the-host ()
  (nls--with
   (let (bad (cases 0) (declined 0))
     (dolist (entry (par-ls-texts))
       (with-temp-buffer
         (when (eq (car entry) 'uni) (set-buffer-multibyte nil))
         (insert (cdr entry))
         (dolist (narrow '(nil t))
           (when narrow (narrow-to-region (+ (point-min) 2) (- (point-max) 3)))
           (dolist (fold '(nil t))
             (setq nls--fold fold)
             (dolist (string (par-ls-strings))
               (dolist (backward '(0 1))
                 (dolist (start (list (+ (point-min) 3) (point-max) (point-min)))
                   (dolist (bound (list nil (+ start (if (= backward 1) -12 12))))
                     (dolist (args '((nil) (t) (other) (nil . 2) (t . -1) (t . 0)))
                       (let* ((limit (and bound (max (point-min) (min (point-max) bound))))
                              (case-fold-search fold)
                              (want (progn
                                      (goto-char start)
                                      (set-match-data (list 1 1))
                                      (condition-case err
                                          (let ((value (funcall (if (= backward 1) #'search-backward #'search-forward)
                                                                string limit (car args) (cdr args))))
                                            (list value (point) (match-beginning 0) (match-end 0)))
                                        (search-failed (list 'search-failed (point) (match-beginning 0) (match-end 0)))
                                        (error (car err)))))
                              (got (progn (goto-char start)
                                          (nls--run string backward limit (car args) (cdr args)))))
                         ;; The model keeps no match data of its own.
                         (when (and (consp got) (null (nth 2 got)))
                           (setq got (list (nth 0 got) (nth 1 got) 1 1)))
                         (cl-incf cases)
                         (cond ((eq got 'declined) (cl-incf declined))
                               ((not (equal got want))
                                (push (list (car entry) narrow fold string backward start limit args want got)
                                      bad)))))))))))))
     (should (> cases 20000))
     (should (< declined (/ cases 3)))
     (should-not (last bad 5)))))

(provide 'nelisp-literal-search-leaf-test)
;;; nelisp-literal-search-leaf-test.el ends here
