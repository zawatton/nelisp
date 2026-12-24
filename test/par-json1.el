;;; par-json1.el --- JSON numeric tokens and buffer boundaries  -*- lexical-binding: t; -*-

(require 'json)
(require 'nadvice)
;; GNU compiles a native trampoline the first time a primitive is redefined,
;; and that compilation changes the match data an item below prints.
(when (boundp 'native-comp-enable-subr-trampolines)
  (setq native-comp-enable-subr-trampolines nil))

(defun par-json1-report (name thunk)
  (prin1 (list name (condition-case err (funcall thunk) (error err))))
  (terpri))

(par-json1-report
 'number-kinds
 (lambda ()
   (json-parse-string
    "[0,-0,17,-24,999999999,1000000000,-999999999,-1000000000,1.0,0.25,-0.0,2e3,-3E-2,2305843009213693952]")))

(par-json1-report
 'integer-overflow
 (lambda ()
   (json-parse-string
    "[999999999999999999,-999999999999999999,2305843009213693951,-2305843009213693952,999999999999999999999999999]")))

(par-json1-report
 'numeric-boundaries
 (lambda ()
   (mapcar (lambda (text)
             (condition-case err (json-parse-string text) (error err)))
           '("1" "-1" "[1,01]" "[1,-01]" " 006" "-01" "1." "0e" "-0e+" "1x" "1 2" "-" "1e9999"
             "[1,]" "[\n1,2?" "[ 1234" "[-12345" "[1\f,2]" "[1,é]"))))

(par-json1-report
 'array-options
 (lambda ()
   (json-parse-string
    "[0,6,{\"é\":null,\"f\":false},true]"
    :array-type 'list :object-type 'alist :null-object '(null) :false-object 0)))

(par-json1-report
 'odd-options
 (lambda ()
   (list (condition-case err (json-parse-string "[1]" :array-type) (error err))
         (with-temp-buffer
           (insert "[1]")
           (goto-char 1)
           (list (condition-case err
                     (json-parse-buffer :object-type 'hash-table :array-type)
                   (error err))
                 (point))))))

(par-json1-report
 'gap-and-point
 (lambda ()
   (mapcar
    (lambda (text)
      (let ((outcomes
             (mapcar (lambda (offset)
                       (with-temp-buffer
                         (insert "x:" text " 1000")
                         (goto-char (+ 3 offset))
                         (insert "X")
                         (delete-char -1)
                         (narrow-to-region 3 (point-max))
                         (goto-char (point-min))
                         (list (json-parse-buffer) (point) (json-parse-buffer) (point))))
                     (number-sequence 0 (length text)))))
        (unless (equal (delete-dups (copy-sequence outcomes)) (list (car outcomes)))
          (error "Results depend on the gap position"))
        (list (length outcomes) (car outcomes))))
    '("[0,-12,123,42]" "[0,-12,1.5e2,42]"))))

(par-json1-report
 'narrowing
 (lambda ()
   (with-temp-buffer
     (insert "[1,2]")
     (narrow-to-region 1 5)
     (goto-char 1)
     (list (condition-case err (json-parse-buffer) (error err))
           (point)))))

(par-json1-report
 'non-ascii-before-point
 (lambda ()
   (with-temp-buffer
     (insert "é[0][7]")
     (goto-char 3)
     (list (json-parse-buffer) (point)))))

(par-json1-report
 'buffer-error
 (lambda ()
   (with-temp-buffer
     (insert "é! [\n -17,019]")
     (goto-char 9)
     (insert "X")
     (delete-char -1)
     (goto-char 3)
     (narrow-to-region 3 (1- (point-max)))
     (string-match "b" "abc")
     (let ((case-fold-search nil)
           (before (point)))
       (list (condition-case err (json-parse-buffer) (error err))
             before (point) (match-data t) case-fold-search)))))

(defun par-json1-callers (name call)
  "Exercise advice and redefinition of NAME through compiled CALL."
  (let ((original (symbol-function name))
        (advice (lambda (fn &rest args) (list 'advised (apply fn args)))))
    (unwind-protect
        (progn
          (advice-add name :around advice)
          (let ((first (funcall call)))
            (advice-remove name advice)
            (fset name (lambda (&rest _) 'redefined))
            (list first (funcall call))))
      (advice-remove name advice)
      (fset name original))))

(par-json1-report
 'string-callers
 (lambda ()
   (let ((parse (byte-compile '(lambda (text) (json-parse-string text)))))
     (par-json1-callers 'json-parse-string (lambda () (funcall parse "[1,2]"))))))

(par-json1-report
 'buffer-callers
 (lambda ()
   (with-temp-buffer
     (insert "[1,2]")
     (goto-char 1)
     ;; Compile first: the compiler may load files and change the match data.
     (let ((caller (byte-compile '(lambda () (json-parse-buffer)))))
       (string-match "b" "abc")
       (let ((calls (par-json1-callers 'json-parse-buffer caller)))
         (list calls (point) (match-data t)))))))

(par-json1-report
 'collection
 (lambda ()
   (let ((gc-cons-threshold 1)
         (text (concat "[" (mapconcat #'number-to-string (number-sequence 0 16999) ",") "]")))
     (let ((result (json-parse-string text)))
       (garbage-collect)
       (list (length result) (aref result 0) (aref result 459) (aref result 16999))))))

(par-json1-report
 'integer-output
 (lambda ()
   (list (json-serialize [0 -1 2305843009213693951 -2305843009213693952])
         (decode-coding-string (json-serialize [1 2 "é" -1 :null :false]) 'utf-8)
         (json-serialize [1 2 0 -1 99999999999999999999999 "x" [4 5]]
                         :null-object 2 :false-object 0))))

(par-json1-report
 'insert-hooks
 (lambda ()
   (with-temp-buffer
     (insert "xy")
     (goto-char 2)
     (let* ((calls nil)
            (after-change-functions
             (list (lambda (beg end old) (push (list beg end old) calls)))))
       (json-insert [1 2 3])
       (list (buffer-string) (point) calls)))))

(par-json1-report
 'insert-errors
 (lambda ()
   (with-temp-buffer
     (insert "xy")
     (goto-char 2)
     (let ((invalid (condition-case err (json-insert [1 2 arbitrary]) (error err)))
           (buffer-read-only t))
       (list invalid
             (condition-case err (json-insert [1 2]) (error (car err)))
             (buffer-string) (point))))))

(par-json1-report
 'writer-callers
 (lambda ()
   (with-temp-buffer
     (let ((encode (byte-compile '(lambda (value) (json-serialize value))))
           (insert-value (byte-compile '(lambda (value) (json-insert value)))))
       (list
        (par-json1-callers 'json-serialize (lambda () (funcall encode [1 2])))
        (par-json1-callers 'json-insert (lambda () (funcall insert-value [1 2])))
        (buffer-string))))))

(par-json1-report
 'writer-collection
 (lambda ()
   (let ((values (make-vector 10001 -2))
         (gc-cons-threshold 1))
     (let ((text (json-serialize values)))
       (garbage-collect)
       (list (length text) (substring text 0 6) (substring text -6)
             (multibyte-string-p text))))))

(when (or (fboundp 'nelisp--json-integer-prefix)
          (fboundp 'nelisp--json-encode-integer-prefix))
  (error "Retired JSON integer prefix entry is still present"))

(par-json1-report
 'reader-representations-and-duplicates
 (lambda ()
   (let ((text "[{\"x\":1,\"y\":null,\"x\":2,\"z\":false},{},[],true]"))
     (mapcar
      (lambda (object-type)
        (mapcar
         (lambda (array-type)
           (let* ((value (json-parse-string text :object-type object-type
                                           :array-type array-type
                                           :null-object 'missing :false-object 'off))
                  (items (append value nil)))
             (list object-type array-type
                   (if (hash-table-p (car items))
                       (let ((table (car items)))
                         (list (hash-table-count table)
                               (mapcar (lambda (key) (gethash key table)) '("x" "y" "z"))))
                     (car items))
                   (if (hash-table-p (nth 1 items)) (hash-table-count (nth 1 items))
                     (nth 1 items))
                   (nth 2 items) (nth 3 items))))
         '(array list)))
      '(hash-table alist plist)))))

(par-json1-report
 'reader-option-priority
 (lambda ()
   (json-parse-string "[{\"x\":null,\"y\":false}]"
                      :array-type 'list :array-type 'array
                      :null-object 41 :null-object 42
                      :object-type 'plist :object-type 'alist
                      :false-object 43 :false-object 44)))

(par-json1-report
 'reader-interns-in-current-obarray
 (lambda ()
   (let ((obarray (obarray-make))
         (read-symbol-shorthands '(("example-" . "wrong-"))))
     (let* ((key (caar (json-parse-string "{\"example-key\":0}" :object-type 'alist)))
            (plist (json-parse-string "{\"é\":1}" :object-type 'plist)))
       (let ((read-symbol-shorthands nil))
         (list (symbol-name key) (eq key (intern-soft "example-key" obarray))
               (symbol-name (car plist)) (eq (car plist) (intern-soft ":é" obarray))))))))

(par-json1-report
 'reader-escapes
 (lambda ()
   (mapcar (lambda (text)
             (condition-case err
                 (let ((value (json-parse-string text)))
                   (list (append value nil) (multibyte-string-p value)))
               (error err)))
           '("\"eé😀\"" "\"\\\"\\\\\\/\\b\\f\\n\\r\\t\\u0000\\u00E9\\uD83D\\uDE00\""
             "\"\\uDC00\"" "\"\\uD800\"" "\"\\uD800\\u0000\""
             "\"\\uD800\\x\"" "\"\\u12\"" "\"\\u0gFF\"" "\"\\q\""))))

(par-json1-report
 'reader-utf8-validation
 (lambda ()
   (mapcar (lambda (bytes)
             (condition-case err
                 (let ((value (json-parse-string (apply #'unibyte-string bytes))))
                   (list (append value nil) (multibyte-string-p value)))
               (error err)))
           '((34 195 169 34) (34 240 159 152 128 34) (34 192 175 34)
             (34 224 128 175 34) (34 237 160 128 34) (34 244 144 128 128 34)
             (34 240 159) (34 255 128 34) (34 195 10 34)))))

(par-json1-report
 'reader-number-boundaries
 (lambda ()
   (mapcar (lambda (text)
             (condition-case err
                 (let ((value (json-parse-string text)))
                   (list value (type-of value)))
               (error err)))
           '("0" "-0" "-0.0" "-0e-400" "23.500e-1" "1e400" "1e-400" "+2"
             "00" "-01" "0x10" "2305843009213693951" "2305843009213693952"
             "-2305843009213693952" "-2305843009213693953"
             "18446744073709551615" "18446744073709551616" "-99999999999999999999999999999"))))

(par-json1-report
 'reader-long-decimals
 (lambda ()
   (let ((zeros (make-string 10000 ?0)))
     (mapcar #'json-parse-string
             (list (concat "1" zeros "e-10000")
                   (concat "0." zeros "1e10001")
                   (concat "0." zeros "1e10000")
                   (concat "-0." zeros "e1000000000"))))))

(par-json1-report
 'reader-depth
 (lambda ()
   (mapcar (lambda (depth)
             (condition-case err
                 (let ((value (json-parse-string
                               (concat (make-string depth ?\[) "0" (make-string depth ?\]))))
                       (n 0))
                   (while (vectorp value)
                     (setq n (1+ n) value (aref value 0)))
                   (list n value))
               (error err)))
           '(10000 10001))))

(par-json1-report
 'reader-outside-token-and-error-positions
 (lambda ()
   (mapcar (lambda (text)
             (condition-case err (json-parse-string text) (error err)))
           '("[]   \r\n" "{}\n false" "{\"é\":\n \"]\", \nx}"
             "[1,]" "{\"x\":1,}" "[\n \"é\" \"é\"]" "truetrue" "t" "[t" "é[]" ""))))

(par-json1-report
 'reader-collection-with-objects
 (lambda ()
   (let* ((document (concat "[" (mapconcat (lambda (_) "{\"k\":\"é\\uD83D\\uDE00\"}")
                                           (make-list 4000 t) ",") "]"))
          (gc-cons-threshold 4096)
          (gc-cons-percentage 0.01)
          (before gcs-done)
          (value (json-parse-string document))
          (collected (> gcs-done before)))
     (garbage-collect)
     (list collected (length value) (gethash "k" (aref value 0))
           (gethash "k" (aref value 3999))))))

(par-json1-report
 'reader-buffer-spans
 (lambda ()
   (let* ((doc "{\"日本\":[\"é😀\",null,false,42]}")
          (bytes (encode-coding-string doc 'utf-8)))
     (mapcar
      (lambda (multibyte)
        (let* ((input (if multibyte doc bytes))
               (n (length input))
               (outcomes
                (mapcar
                 (lambda (gap)
                   (with-temp-buffer
                     (set-buffer-multibyte multibyte)
                     (insert "xx" input " true !")
                     (goto-char (+ 3 gap))
                     (insert "x")
                     (delete-char -1)
                     (narrow-to-region 3 (point-max))
                     (goto-char 3)
                     (let* ((result (json-parse-buffer :object-type 'plist :array-type 'list
                                                        :null-object 'empty :false-object 0))
                            (next (point)))
                       (list result next (json-parse-buffer) (point)))))
                 (number-sequence 0 n))))
          (unless (equal (delete-dups (copy-sequence outcomes)) (list (car outcomes)))
            (error "Gap changes the Unicode parse"))
          (list multibyte (1+ n) (car outcomes))))
      '(t nil)))))

(par-json1-report
 'reader-buffer-utf8-error
 (lambda ()
   (mapcar
    (lambda (bytes)
      (with-temp-buffer
        (set-buffer-multibyte nil)
        (insert "xx" (apply #'unibyte-string bytes) " suffix")
        (narrow-to-region 3 (+ 3 (length bytes)))
        (goto-char 5)
        (insert "x")
        (delete-char -1)
        (goto-char 3)
        (let ((result (condition-case err (json-parse-buffer) (error err))))
          (list result (point)))))
    '((34 195 10 34) (34 240 159) (34 192 128 34)))))

(par-json1-report
 'reader-buffer-options-and-nonstrict-tail
 (lambda ()
   (with-temp-buffer
     (insert "前[0,{\"x\":null,\"x\":false},1.5]2suffix")
     (goto-char 2)
     (let* ((value (json-parse-buffer :object-type 'alist :array-type 'list
                                      :null-object 4 :false-object 5))
            (first-point (point))
            (second (json-parse-buffer))
            (second-point (point))
            (third (condition-case err (json-parse-buffer) (error err))))
       (list value first-point second second-point third (point))))))

(par-json1-report
 'writer-options-and-byte-escapes
 (lambda ()
   (let ((print-escape-nonascii nil)
         (text (concat (apply #'string (number-sequence 0 32)) "\"\\/é日本😀")))
     (mapcar
      (lambda (options)
        (let* ((n (if (plist-member options :null-object)
                      (plist-get options :null-object) :null))
               (f (if (plist-member options :false-object)
                      (plist-get options :false-object) :false))
               (bytes (apply #'json-serialize (vector text n f nil t -0.0 1.25) options)))
          (list (multibyte-string-p bytes) (decode-coding-string bytes 'utf-8))))
      '(() (:null-object nil :false-object t)
        (:false-object :null :null-object :false)
        (:null-object :null :false-object :null)
        (:null-object nil :null-object :null :false-object :false))))))

(par-json1-report
 'writer-assoc-key-identity
 (lambda ()
   (let ((a (make-symbol "x")) (b (make-symbol "x")) (unicode (intern "日本")))
     (mapcar (lambda (value) (decode-coding-string (json-serialize value) 'utf-8))
             (list (list (cons a 1) (cons b 2) (cons a 3) '(:key . 4) '(: . 5)
                         '(nil . 6) '(t . 7) (cons unicode 8))
                   (list a 1 b 2 a 3 :key 4 : 5 nil 6 t 7 unicode 8))))))

(par-json1-report
 'writer-hash-table-order
 (lambda ()
   (let ((table (make-hash-table :test 'equal)))
     (puthash "a" [] table)
     (puthash "b" :null table)
     (puthash "c" "é" table)
     (remhash "b" table)
     (puthash "d" 9223372036854775808 table)
     (puthash "a" :false table)
     (decode-coding-string (json-serialize table) 'utf-8))))

(par-json1-report
 'writer-errors
 (lambda ()
   (let ((hash (make-hash-table)) (alist (list '(x . 1))) (plist (list :x 1))
         (vector (make-vector 1 nil)))
     (puthash 'x 1 hash)
     (setcdr alist alist)
     (setcdr (cdr plist) plist)
     (aset vector 0 vector)
     (mapcar (lambda (value)
               (let ((print-circle t))
                 ;; Leave out the cyclic datum itself. Its identity is
                 ;; checked separately below.
                 (condition-case err (json-serialize value)
                   (circular-list (list (car err) (eq value (cadr err))))
                   (error err))))
             (list hash (unibyte-string 195 169) (string #xd800) (string #x110000)
                   '(wrong-type) '((x . 1) invalid) '(23 4) '(x . y)
                   '((x . 1) . y) 'some-symbol 1.0e+INF 0.0e+NaN
                   alist plist vector)))))

(par-json1-report
 'writer-depth-and-number-boundaries
 (lambda ()
   (let ((float-output-format "%.2f"))
     (list
      (json-serialize [2305843009213693951 2305843009213693952
                       -2305843009213693952 -2305843009213693953
                       -0.0 1.2345678901234567 1.0e-300 1.0e100])
      (mapcar (lambda (depth)
                (let ((value 0))
                  (dotimes (_ depth) (setq value (vector value)))
                  (condition-case err (length (json-serialize value)) (error err))))
              '(49 50 51))))))

(par-json1-report
 'writer-collection-with-objects
 (lambda ()
   (let* ((v (make-vector 4000 nil))
          (items '((a . "é😀\\\t") (b . 18446744073709551617) (c . 1.25)))
          (expected (concat "[" (mapconcat
                                 (lambda (_) "{\"a\":\"é😀\\\\\\t\",\"b\":18446744073709551617,\"c\":1.25}")
                                 (make-list 4000 t) ",") "]")))
     (dotimes (i (length v)) (aset v i (copy-tree items)))
     (let* ((gc-cons-threshold 4096) (gc-cons-percentage 0.01)
            (before gcs-done) (bytes (json-serialize v))
            (collected (> gcs-done before)))
       (garbage-collect)
       (list collected (length bytes)
             (equal (decode-coding-string bytes 'utf-8) expected))))))

(par-json1-report
 'writer-sentinel-identity
 (lambda ()
   (let ((a (/ 5.0 4.0)) (b (/ 5.0 4.0))
         (x (copy-sequence "x")) (y (copy-sequence "x")))
     (list (json-serialize (vector a b x y) :null-object a :false-object x)
           (let* ((symbols-with-pos-enabled t)
                  (key (position-symbol 'a 31)))
             (list (json-serialize (vector key) :null-object 'a)
                   (json-serialize (list (cons key 7)))))))))

(par-json1-report
 'writer-many-duplicate-symbol-keys
 (lambda ()
   (let* ((keys (mapcar (lambda (i) (make-symbol (format "k%d" i))) (number-sequence 0 69)))
          (alist (mapcar (lambda (key) (cons key 1)) keys))
          (more (mapcar (lambda (key) (cons key 2)) (reverse keys)))
          (bytes (json-serialize (append alist more)))
          (result (json-parse-string bytes)))
     (list (hash-table-count result) (gethash "k0" result) (gethash "k17" result)
           (gethash "k69" result) (string-prefix-p "{\"k0\":1," bytes)))))

(par-json1-report
 'insert-gap-markers-and-representation
 (lambda ()
   (mapcar
    (lambda (mode)
      (with-temp-buffer
        (set-buffer-multibyte mode)
        (insert "aXYZz")
        (goto-char 3)
        (insert "x")
        (delete-char -1)
        (let ((before (copy-marker 2)) (plain (copy-marker 3))
              (moving (copy-marker 3 t)) (after (copy-marker 5)))
          (narrow-to-region 2 6)
          (json-insert ["é日本😀" nil :x :y] :null-object :x :false-object :y)
          (list (if mode (buffer-string) (decode-coding-string (buffer-string) 'utf-8))
                (point) (position-bytes (point)) (point-min) (point-max)
                (mapcar #'marker-position (list before plain moving after))))))
    '(nil t))))

(par-json1-report
 'insert-hook-point-and-error
 (lambda ()
   (with-temp-buffer
     (insert "abcd")
     (goto-char 3)
     (set-buffer-modified-p nil)
     (let* ((events nil)
            (before-change-functions
             (list (lambda (beg end) (push (list 'before beg end (point)) events))))
            (after-change-functions
             (list (lambda (beg end old) (push (list 'after beg end old (point)) events))))
            (failure (condition-case err (json-insert [unexpected]) (error err)))
            (untouched (list (buffer-string) (point) (buffer-modified-p) events)))
       (json-insert "€😀")
       (list failure untouched (buffer-string) (point) (nreverse events))))))

(par-json1-report
 'insert-read-only-and-undo
 (lambda ()
   (with-temp-buffer
     (buffer-enable-undo)
     (insert "abcd")
     (goto-char 3)
     (setq buffer-undo-list nil)
     (let* ((buffer-read-only t)
            (invalid (condition-case err (json-insert 'unexpected) (error err)))
            (read-only (condition-case err (json-insert 1) (error (car err))))
            (inhibit-read-only t))
       (json-insert nil)
       (list invalid read-only (buffer-string) (point) buffer-undo-list)))))

(par-json1-report
 'insert-float-format-in-hooks
 (lambda ()
   (with-temp-buffer
     (let* ((float-output-format "%.4f")
            (events nil)
            (before-change-functions
             (list (lambda (&rest _) (push float-output-format events))))
            (after-change-functions
             (list (lambda (&rest _)
                     (push float-output-format events)
                     (setq float-output-format "%.7f")))))
       (json-insert 1.234)
       (list (buffer-string) (nreverse events) float-output-format)))))

(par-json1-report
 'insert-before-hook-moves-point
 (lambda ()
   (with-temp-buffer
     (insert "abcd")
     (goto-char 3)
     (let ((events nil)
           (before-change-functions (list (lambda (&rest _) (garbage-collect) (goto-char 2)))))
       (let ((after-change-functions
              (list (lambda (beg end old) (push (list beg end old (point)) events)))))
         (json-insert "é"))
       (list (buffer-string) (point) events)))))

(par-json1-report
 'insert-combined-change-hooks
 (lambda ()
   (with-temp-buffer
     (insert "xy")
     (goto-char 2)
     (let* ((events nil)
            (after-change-functions
             (list (lambda (beg end old) (push (list beg end old (point)) events)))))
       (combine-after-change-calls
         (json-insert 1)
         (json-insert "€"))
       (let ((inhibit-modification-hooks t)) (json-insert 2))
       (list (buffer-string) (point) events)))))

(par-json1-report
 'insert-inherits-sticky-properties
 (lambda ()
   (with-temp-buffer
     (insert "ab")
     (put-text-property 1 2 'face 'bold)
     (goto-char 2)
     (json-insert "é")
     (list (buffer-substring-no-properties (point-min) (point-max))
           (point)
           (mapcar (lambda (pos) (get-text-property pos 'face)) '(1 2 3 4 5))))))

(par-json1-report
 'insert-unbinds-float-format-before-after-hooks
 (lambda ()
   (with-temp-buffer
     (let* ((float-output-format "%.3e")
           events
           (watch (lambda (_symbol new operation _where)
                    (push (list operation new) events))))
       (setq-local before-change-functions
                   (list (lambda (&rest _) (push (list 'before float-output-format) events))))
       (setq-local after-change-functions
                   (list (lambda (&rest _)
                           (push (list 'after float-output-format) events)
                           (setq float-output-format "%.2e"))))
       (add-variable-watcher 'float-output-format watch)
       (unwind-protect
           (progn (json-insert [1.235])
                  (list (buffer-string) float-output-format (nreverse events)))
         (remove-variable-watcher 'float-output-format watch))))))


(par-json1-report
 'insert-change-hook-error-state
 (lambda ()
   (mapcar
    (lambda (hook)
      (with-temp-buffer
        (insert "abcdef") (goto-char 3)
        (let ((deactivate-mark nil))
          (set (make-local-variable hook) (list (lambda (&rest _) (error "change"))))
          (list hook (condition-case err (json-insert [1]) (error err))
                (symbol-value hook) deactivate-mark (buffer-string) (point)))))
    '(before-change-functions after-change-functions))))
(par-json1-report
 'reader-special-keys-in-custom-obarray
 (lambda ()
   (let ((obarray (obarray-make)))
     (mapcar (lambda (pair)
               (let ((key (car pair)))
                 (list (symbol-name key) (eq key nil) (eq key t))))
             (json-parse-string "{\"nil\":1,\"t\":2,\"\\u006eil\":3}" :object-type 'alist)))))

(par-json1-report
 'reader-invalid-obarray
 (lambda ()
   (let ((obarray nil))
     (condition-case err (json-parse-string "{\"a\":1}" :object-type 'alist)
       (error (list err (obarrayp obarray)))))))

(par-json1-report
 'writer-float-format-watcher
 (lambda ()
   (mapcar
    (lambda (format)
      (let* ((float-output-format format)
             events
             (watch (lambda (_symbol new operation _where)
                      (push (list operation new) events))))
        (add-variable-watcher 'float-output-format watch)
        (unwind-protect
            (list (json-serialize [1.235]) float-output-format (nreverse events))
          (remove-variable-watcher 'float-output-format watch))))
    '(nil "%.3e"))))

(par-json1-report
 'json-point-updates-do-not-call-goto-char
 (lambda ()
   (with-temp-buffer
     (insert "x[1]y")
     (goto-char 2)
     (let ((original (symbol-function 'goto-char)))
       (unwind-protect
           (progn
             (fset 'goto-char (lambda (&rest _) (error "Indirect goto-char")))
             (let ((value (json-parse-buffer)))
               (setq-local after-change-functions (list #'ignore))
               (json-insert "{}")
               (list value (buffer-string) (point))))
         (fset 'goto-char original))))))

(par-json1-report
 'insert-first-hook-relocates-change-boundary
 (lambda ()
   (with-temp-buffer
     (insert "abcd")
     (set-buffer-modified-p nil)
     (goto-char 3)
     (let (events)
       (setq-local first-change-hook
                   (list (lambda () (save-excursion (goto-char 1) (insert "x")))))
       (setq-local before-change-functions
                   (list (lambda (beg end) (push (list 'before beg end (point)) events))))
       (setq-local after-change-functions
                   (list (lambda (beg end old) (push (list 'after beg end old (point)) events))))
       (json-insert "é")
       (list (buffer-string) (point) (nreverse events))))))
(princ "PAR-JSON1-COMPLETE\n")
