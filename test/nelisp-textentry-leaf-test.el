;;; nelisp-textentry-leaf-test.el --- native text entries on a model -*- lexical-binding: t; -*-

;; Leaves of `nl_fl_w' (lisp/nelisp-cc-fx-call-primitives.el) run in the host on
;; the gap buffer model of nelisp-move-to-column-leaf-test.el, with the gap in
;; the middle of the text; the host's own functions give the expected answers.

(require 'ert)
(require 'cl-lib)
(require 'nelisp-move-to-column-leaf-test)

(defconst ntl--functions
  '(nl_fl_char_bytes nl_fl_char_byte nl_fl_subst_same nl_fl_subst_find
    nl_fl_subst_put nl_fl_node nl_fl_tab_width))

(defmacro ntl--with (&rest body)
  "Run BODY with the entries' leaves defined over the model."
  `(nmc--with
    (cl-letf (((symbol-function 'ptr-write-u8)
               (lambda (p i v) (puthash (+ p i) (logand v 255) nsk--bytes))))
      (dolist (name ntl--functions)
        (let ((def (ndc--find name (cdr nelisp-cc-fx-call-primitives--source))))
          (fset name (eval (ndc--host (cons 'lambda (cddr def))) t))))
      (unwind-protect (progn ,@body)
        (dolist (name ntl--functions) (fmakunbound name))))))

(defun ntl--text (r gap len)
  "The LEN characters of the model record R, whose gap is at character GAP."
  (let* ((h (- (nsk--read64 r 24) 4)) (data (nsk--read64 h 24)) (cap (nsk--read64 h 0))
         (gbyte (ash (nsk--read64 r 144) -2)) (bytes (ash (nsk--read64 r 152) -2))
         (take (lambda (from to)
                 (apply #'unibyte-string
                        (cl-loop for i from from below to collect (nsk--read8 data i))))))
    (ignore gap len)
    (let ((all (concat (funcall take 0 gbyte)
                       (funcall take (+ gbyte (- cap bytes)) cap))))
      (if enable-multibyte-characters (decode-coding-string all 'utf-8) all))))

(ert-deftest ntl-subst-char-matches-the-host ()
  (ntl--with
   (let ((cases 0) bad)
     (dolist (text '("" "a" "banana band" "a\nb\n\nc\n" "éaüéüé日本é" "日本日x本日" "🙂a🙃🙂é"))
       (dolist (multibyte '(t nil))
         (dolist (pair '((?a ?b) (?\n ?\s) (?b ?b) (?é ?ü) (?日 ?本) (?🙂 ?🙃) (?a ?z)))
           (with-temp-buffer
             (unless multibyte (set-buffer-multibyte nil))
             (insert (if multibyte text (encode-coding-string text 'utf-8)))
             (when (or multibyte (< (car pair) 128))
               (dotimes (lo (buffer-size))
                 (dolist (hi (list (buffer-size) (/ (+ lo (buffer-size)) 2)))
                   (let* ((gap (nmc--setup)) (r (- nmc--record 6)) (uni (if multibyte 0 1))
                          (from (car pair)) (to (cadr pair)) (state (alloc-bytes 16 8))
                          (n (if multibyte (nl_fl_char_bytes from) 1)) (count 0)
                          (want (let ((size (buffer-size)) (b (current-buffer)))
                                  (ignore size)
                                  (with-temp-buffer
                                    (set-buffer-multibyte multibyte)
                                    (insert-buffer-substring b)
                                    (subst-char-in-region (1+ lo) (1+ hi) from to)
                                    (buffer-string)))))
                     (ptr-write-u64 state 0 lo)
                     (ptr-write-u64 state 8 (aref nsk--byte-of lo))
                     (while (= 1 (nl_fl_subst_find r from n uni hi state))
                       (nl_fl_subst_put r to n (ptr-read-u64 state 8))
                       (ptr-write-u64 state 0 (1+ (ptr-read-u64 state 0)))
                       (ptr-write-u64 state 8 (+ n (ptr-read-u64 state 8)))
                       (cl-incf count))
                     (cl-incf cases)
                     (unless (equal want (ntl--text r gap (buffer-size)))
                       (push (list text multibyte pair lo hi) bad))))))))))
     (should (> cases 300))
     (should-not bad))))

(ert-deftest ntl-char-bytes-are-the-internal-form ()
  (ntl--with
   (dolist (c (list 0 127 128 #x7ff #x800 #xffff #x10000 #x10ffff))
     (let ((bytes (append (encode-coding-string (string c) 'utf-8-emacs) nil))
           (n (nl_fl_char_bytes c)))
       (should (= n (length bytes)))
       (should (equal bytes (cl-loop for i below n
                                     collect (logand 255 (nl_fl_char_byte c n i)))))))
   ;; Raw bytes and characters of five bytes are left to Lisp.
   (should (= 0 (nl_fl_char_bytes #x200000)))
   (should (= 0 (nl_fl_char_bytes #x3fff80)))
   (should (= 0 (nl_fl_char_bytes -1)))))

(ert-deftest ntl-interval-lookup ()
  (let* ((out (make-vector 8 0))
         ;; Nodes: (LEFT RIGHT LENGTH PLIST TOTAL PRIORITY), nil is 3.
         (nodes '((8 . (3 3 13 100 13 1)) (16 . (3 3 21 101 21 1))
                  (24 . (8 16 5 102 37 1)))))
    (cl-letf (((symbol-function 'nl_tp_vec_len) (lambda (n) (if (assq n nodes) 6 -1)))
              ((symbol-function 'nl_tp_slot) (lambda (n i) (nth i (cdr (assq n nodes)))))
              ((symbol-function 'nl_tp_left_total)
               (lambda (l) (if (= l 3) 0 (ash (nth 4 (cdr (assq l nodes))) -2))))
              ((symbol-function 'ptr-write-u64) (lambda (_p i v) (aset out (/ i 8) v))))
      (let ((lookup (eval (ndc--host
                           (cons 'lambda
                                 (cddr (ndc--find 'nl_fl_node
                                                  (cdr nelisp-cc-fx-call-primitives--source)))))
                          t)))
        ;; Lengths 3, 1 and 5.
        (dotimes (k 9)
          (should (equal (list (funcall lookup 24 k 0) (aref out 6))
                         (cond ((< k 3) '(8 3)) ((= k 3) '(24 4)) (t '(16 9))))))
        (should (= 0 (funcall lookup 24 9 0)))
        (should (= 0 (funcall lookup 40 0 0)))))))

(provide 'nelisp-textentry-leaf-test)
;;; nelisp-textentry-leaf-test.el ends here
