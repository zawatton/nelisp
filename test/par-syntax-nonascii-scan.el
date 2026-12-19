;;; par-syntax-nonascii-scan.el --- Syntax scans over non-ASCII text -*- lexical-binding: t; -*-
;; The partial parser keeps the syntax codes of non-ASCII characters between
;; scans.  Every table here sets the classes it uses, so the rows do not depend
;; on the standard table's non-ASCII defaults.
(setq print-escape-newlines t)

(defun par-sna-table (&optional parent)
  (let ((table (make-syntax-table parent)))
    (modify-syntax-entry '(#x3041 . #x9fff) "w" table)
    (modify-syntax-entry ?、 "." table)
    (modify-syntax-entry ?「 "(」" table)
    (modify-syntax-entry ?」 ")「" table)
    (modify-syntax-entry ?\" "\"" table)
    (modify-syntax-entry ?# "<" table)
    (modify-syntax-entry ?\n ">" table)
    table))

(defun par-sna-states (&optional from)
  "The parser state at every position, in one scan and resumed in two."
  (let ((all nil) (from (or from (point-min))) (pos nil))
    (setq pos from)
    (while (<= pos (point-max))
      (let* ((whole (parse-partial-sexp from pos))
             (mid (/ (+ from pos) 2))
             (part (parse-partial-sexp from mid))
             (rest (parse-partial-sexp mid pos nil nil part)))
        (push (list (nth 0 whole) (nth 1 whole) (nth 2 whole) (nth 3 whole)
                    (nth 4 whole) (nth 5 whole) (nth 8 whole) (nth 9 whole)
                    (equal (list (nth 0 whole) (nth 3 whole) (nth 4 whole) (nth 8 whole))
                           (list (nth 0 rest) (nth 3 rest) (nth 4 rest) (nth 8 rest))))
              all))
      (setq pos (1+ pos)))
    (nreverse all)))

(defmacro par-sna-case (name text &rest body)
  (declare (indent 2))
  `(progn
     (prin1 (list ',name
                  (condition-case err
                      (with-temp-buffer
                        (insert ,text)
                        (with-syntax-table (par-sna-table) ,@body))
                    (error (list 'error (car err))))))
     (terpri)))

(defconst par-sna-ja "日本語「本文、漢字」です\"引用「文」\"続き#注釈「開\n次の行")
(defconst par-sna-mix "abc 日本「x y、z」 \"q 語 q\" w# c 注\nあ b")
(defconst par-sna-ascii "abc (x y) \"q r\" w# c (\nd b")

(par-sna-case japanese par-sna-ja (par-sna-states))
(par-sna-case mixed par-sna-mix (par-sna-states))
(par-sna-case ascii par-sna-ascii (par-sna-states))

;; The gap on both sides of, and inside, the scanned text.
(par-sna-case gap par-sna-mix
  (let (all)
    (dotimes (gap (buffer-size))
      (goto-char (1+ gap)) (insert "x") (delete-char -1)
      (push (parse-partial-sexp 1 (point-max)) all))
    (nreverse all)))

;; Characters that share their low byte, in different classes.
(par-sna-case same-low-byte "あㅂ㉂㍂㑂「あㅂ㉂」㍂㑂"
  (modify-syntax-entry #x3142 "." (syntax-table))
  (modify-syntax-entry #x3242 "(㍂" (syntax-table))
  (modify-syntax-entry #x3342 ")㉂" (syntax-table))
  (modify-syntax-entry #x3442 "\"" (syntax-table))
  (modify-syntax-entry #x3042 "_" (syntax-table))
  (par-sna-states))

;; The table, then its parent, edited between scans of the same text.
(par-sna-case table-edit "語 日本 語日 (語)"
  (let ((scan (lambda () (parse-partial-sexp 1 (point-max)))) (all nil))
    (push (funcall scan) all)
    (modify-syntax-entry ?日 "(本" (syntax-table))
    (push (funcall scan) all)
    (modify-syntax-entry ?日 "\"" (syntax-table))
    (push (funcall scan) all)
    (modify-syntax-entry '(#x65e0 . #x65ef) "<" (syntax-table))
    (push (funcall scan) all)
    (aset (syntax-table) ?日 (string-to-syntax "w"))
    (push (funcall scan) all)
    (set-char-table-range (syntax-table) ?日 (string-to-syntax "("))
    (push (funcall scan) all)
    (nreverse all)))

(par-sna-case parent-edit "語 日本 語日"
  (let* ((parent (par-sna-table)) (other (par-sna-table))
         (child (make-syntax-table parent)) (all nil)
         (scan (lambda () (push (with-syntax-table child
                                  (parse-partial-sexp 1 (point-max)))
                                all))))
    (funcall scan)
    (modify-syntax-entry ?日 "(" parent)
    (funcall scan)
    (modify-syntax-entry ?日 ")" other)
    (set-char-table-parent child other)
    (funcall scan)
    (modify-syntax-entry ?日 "\"" child)
    (funcall scan)
    (nreverse all)))

(par-sna-case two-tables "日 (日) 日"
  (let ((open (par-sna-table)) (word (par-sna-table)) (all nil))
    (modify-syntax-entry ?日 "(" open)
    (dotimes (_ 2)
      (dolist (table (list open word))
        (push (with-syntax-table table (parse-partial-sexp 1 (point-max))) all)))
    (nreverse all)))

;; A propertizer that edits the table and adds properties inside a scan.
(par-sna-case propertizer "日日日\n日日日\n日日日\n"
  (let ((table (syntax-table)) (calls 0))
    (setq-local parse-sexp-lookup-properties t)
    (setq-local syntax-propertize-chunk-size 4)
    (setq-local syntax-propertize-function
                (lambda (start end)
                  (setq calls (1+ calls))
                  (modify-syntax-entry ?日 "(" table)
                  (put-text-property start (min (1+ start) end)
                                     'syntax-table (string-to-syntax "."))))
    (let ((before (car (parse-partial-sexp 1 (point-max)))))
      (syntax-propertize (point-max))
      (list before (car (parse-partial-sexp 1 (point-max))) (> calls 0)))))

(par-sna-case properties par-sna-mix
  (setq-local parse-sexp-lookup-properties t)
  (put-text-property 5 6 'syntax-table (string-to-syntax "("))
  (put-text-property 6 7 'syntax-table (string-to-syntax ")"))
  (let ((table (par-sna-table)))
    (modify-syntax-entry ?あ "\"" table)
    (put-text-property 27 28 'syntax-table table))
  (list (par-sna-states)
        (progn (setq-local parse-sexp-lookup-properties nil)
               (parse-partial-sexp 1 (point-max)))))

(par-sna-case narrowed par-sna-ja
  (narrow-to-region 4 22)
  (list (par-sna-states)
        (condition-case err (parse-partial-sexp 1 22) (error (car err)))
        (condition-case err (parse-partial-sexp 4 23) (error (car err)))))

(par-sna-case raw-bytes (concat "日" (string (unibyte-char-to-multibyte 200)) "(本" (string (unibyte-char-to-multibyte 255)) ")")
  (modify-syntax-entry (unibyte-char-to-multibyte 200) "(" (syntax-table))
  (modify-syntax-entry (unibyte-char-to-multibyte 255) ")" (syntax-table))
  (par-sna-states))

;; Stops, and the backward scans that use the same codes.
(par-sna-case stops par-sna-ja
  (let (all)
    (dotimes (i (buffer-size))
      (push (list (progn (parse-partial-sexp (1+ i) (point-max) 1) (point))
                  (progn (parse-partial-sexp (1+ i) (point-max) nil t) (point))
                  (progn (parse-partial-sexp (1+ i) (point-max) nil nil nil t) (point))
                  (progn (parse-partial-sexp (1+ i) (point-max) nil nil nil 'syntax-table) (point)))
            all))
    (nreverse all)))

(par-sna-case backward par-sna-ja
  (let (all)
    (dotimes (i (buffer-size))
      (goto-char (- (point-max) i))
      (push (list (forward-comment -1) (point)
                  (condition-case err (scan-sexps (- (point-max) i) -1) (error (car err))))
            all))
    (nreverse all)))
