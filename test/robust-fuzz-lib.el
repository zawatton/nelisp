;;; robust-fuzz-lib.el --- call C functions with wrong arguments -*- lexical-binding: t; -*-

;; Loaded by GNU Emacs and by NeLisp alike: by test/robust-fuzz.py (one
;; process per function) and by the rows test/par-robust-*.el.  A case is
;; (ID KIND . ARGUMENT-KEYS); its result is one line, so the two runtimes can
;; be compared text for text.

;;; Argument values.  Each is built afresh for every case, because some
;; functions modify what they are given.

(defun rf--circular ()
  (let ((l (list 1 2 3)))
    (setcdr (cdr (cdr l)) l)
    l))

(defun rf--dead-buffer ()
  (let ((b (get-buffer-create "rf-dead")))
    (kill-buffer b)
    b))

(defun rf--killed-marker ()
  (let ((b (get-buffer-create "rf-gone")) m)
    (with-current-buffer b
      (insert "xyz")
      (setq m (copy-marker 2)))
    (kill-buffer b)
    m))

(defun rf--value (key)
  (cond
   ((eq key 'nil) nil)
   ((eq key 't) t)
   ((eq key '0) 0)
   ((eq key '1) 1)
   ((eq key 'neg) -1)
   ((eq key 'maxfix) most-positive-fixnum)
   ((eq key 'minfix) most-negative-fixnum)
   ((eq key 'big) (expt 2 80))
   ((eq key 'negbig) (- (expt 2 80)))
   ((eq key 'float) 1.5)
   ((eq key 'inf) 1.0e+INF)
   ((eq key 'nan) 0.0e+NaN)
   ((eq key 'empty) (copy-sequence ""))
   ((eq key 'str) (copy-sequence "abc"))
   ((eq key 'long) (make-string 100000 ?a))
   ((eq key 'multi) (copy-sequence "日本語é"))
   ((eq key 'raw) (unibyte-string 200 255 0))
   ((eq key 'sym) 'rf-sym)
   ((eq key 'kw) :rf-key)
   ((eq key 'list) (list 1 2 3))
   ((eq key 'circ) (rf--circular))
   ((eq key 'dot) (cons 1 2))
   ((eq key 'vec) (vector 1 2))
   ((eq key 'evec) (vector))
   ((eq key 'dead) (rf--dead-buffer))
   ((eq key 'marker) (rf--killed-marker))
   ((eq key 'hash) (make-hash-table))
   ((eq key 'fun) (lambda (&rest _) nil))))

(defconst rf-keys
  '(nil t 0 1 neg maxfix minfix big negbig float inf nan empty str long multi
        raw sym kw list circ dot vec evec dead marker hash fun))

;;; Cases.

(defun rf-cases (min max)
  "Cases for a function taking MIN to MAX arguments (MAX nil: any number)."
  (let ((cases nil)
        (n (max min 1))
        (positions (if max (min max 3) 3)))
    (when (= min 0) (push '() cases))
    (when (> min 0) (push '() cases))
    (when (> min 1) (push (make-list (1- min) 'nil) cases))
    (when max (push (make-list (1+ max) 'nil) cases))
    (unless (equal max 0)
      (dolist (key rf-keys)
        (push (make-list n key) cases))
      (let ((pos 0))
        (while (< pos positions)
          (let ((len (max n (1+ pos) (if (eql max 1) 1 2))))
            (dolist (key rf-keys)
              (let ((args nil) (i 0))
                (while (< i len)
                  (push (cond ((= i pos) key)
                              ((< i min) '1)
                              (t 'nil))
                        args)
                  (setq i (1+ i)))
                (setq args (nreverse args))
                (unless (member args cases) (push args cases)))))
          (setq pos (1+ pos)))))
    (nreverse cases)))

;;; Printing a result.

(defun rf--clip (s)
  (if (> (length s) 160)
      (concat (substring s 0 120) "...[" (number-to-string (length s)) "]")
    s))

(defun rf--print (x args)
  "Print X, writing $N for the Nth of ARGS itself."
  (let ((tail args) (i 1) (name nil))
    (while (and tail (not name))
      (when (and (eql x (car tail)) x (not (eq x t)) (not (eq x 0)))
        (setq name (concat "$" (number-to-string i))))
      (setq tail (cdr tail) i (1+ i)))
    (or name
        (cond
         ((bufferp x)
          (if (buffer-live-p x)
              (concat "#<buffer " (rf--stable (buffer-name x)) ">")
            "#<killed buffer>"))
         (t (let ((print-circle t)
                  (print-length 8)
                  (print-level 4)
                  (print-gensym nil)
                  (print-escape-newlines t)
                  (print-escape-control-characters t)
                  (print-escape-nonascii t)
                  (print-escape-multibyte t))
              (rf--clip (rf--stable (prin1-to-string x)))))))))

(defun rf--stable (s)
  (let ((home (getenv "HOME")))
    (when (and home (> (length home) 1))
      (setq s (replace-regexp-in-string (regexp-quote home) "~HOME" s t t))))
  (setq s (replace-regexp-in-string "0x[0-9a-f]+" "0xX" s t t))
  (replace-regexp-in-string " \\*temp\\*-[0-9]+" " *temp*-N" s t t))

(defun rf--result (name args volatile)
  (condition-case err
      (let ((value (apply name args)))
        (concat "=" (if volatile
                        (symbol-name (type-of value))
                      (rf--print value args))))
    ((error quit)
     (let ((data (let ((d (cdr err)))
                   (if (and (eq (car err) 'wrong-number-of-arguments) (consp d)
                            (functionp (car d)) (or (not (symbolp (car d))) (let ((f (indirect-function (car d)))) (or (and (fboundp 'native-comp-function-p) (native-comp-function-p f)) (and (fboundp 'subr-native-elisp-p) (subr-native-elisp-p f))))))
                       (cons (func-arity (car d)) (cdr d))
                     d)))
           (out (concat "!" (symbol-name (car err))))
           (n 0))
       (while (and (consp data) (< n 6))
         (setq out (concat out " " (rf--print (car data) args))
               data (cdr data)
               n (1+ n)))
       (when (and data (< n 6))
         (setq out (concat out " . " (rf--print data args))))
       out))))

(defun rf-call (name keys volatile)
  "Call NAME with the values of KEYS and return the printed result."
  (let ((work (get-buffer-create "rf-work"))
        (junk (get-buffer-create "rf-output")))
    (save-current-buffer
      (set-buffer work)
      (widen)
      (erase-buffer)
      (insert "one two\nthree\n")
      (goto-char 3)
      (let ((standard-output junk)
            (standard-input "rf-input")
            (inhibit-message t)
            (args (mapcar #'rf--value keys))
            ;; The same everywhere, and nothing can be written there.
            (default-directory "/nonexistent-rf/"))
        (rf--result name args volatile)))))

(defun rf-run (name min max volatile start &optional skip)
  "Report every case of NAME from case number START on, one line each.
SKIP lists case numbers that are not run."
  (let ((i 0))
    (dolist (keys (rf-cases min max))
      (when (and (>= i start) (not (memq i skip)))
        (message "@@RF-BEGIN %d %S" i keys)
        (message "@@RF %d %s" i (rf-call name keys volatile)))
      (setq i (1+ i)))
    (message "@@RF-END")))

(defun rf-row (name min max volatile skip)
  "Print the results of NAME for a comparison row, grouping equal results."
  (let ((i 0) (groups nil))
    (dolist (keys (rf-cases min max))
      (unless (memq i skip)
        (let* ((result (rf-call name keys volatile))
               (group (assoc result groups)))
          (if group
              (setcdr group (cons i (cdr group)))
            (push (list result i) groups))))
      (setq i (1+ i)))
    (dolist (group (nreverse groups))
      (let ((ids (nreverse (cdr group)))
            (spans nil))
        (while ids
          (let ((first (car ids)) (last (car ids)))
            (setq ids (cdr ids))
            (while (and ids (= (car ids) (1+ last)))
              (setq last (car ids) ids (cdr ids)))
            (push (if (= first last)
                      (number-to-string first)
                    (format "%d-%d" first last))
                  spans)))
        (princ (concat (symbol-name name) " "
                       (mapconcat #'identity (nreverse spans) ",")
                       " " (car group) "\n"))))))

(provide 'robust-fuzz-lib)
;;; robust-fuzz-lib.el ends here
