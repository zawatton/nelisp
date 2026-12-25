;;; ir-json1-rows.el --- JSON workloads shared by Ir and wall time  -*- lexical-binding: t; -*-

(require 'bytecomp)

(defun selfgate-json1-fixture (corpus)
  "Return (JSON VALUE OBJECT-TYPE) for CORPUS."
  (pcase corpus
    ("num"
     (let ((numbers (number-sequence 0 9999)))
       (list (concat "[" (mapconcat #'number-to-string numbers ",") "]")
             (vconcat numbers) 'hash-table)))
    ("str"
     (list (concat "[" (mapconcat #'identity (make-list 10000 "\"item\"") ",") "]")
           (make-vector 10000 "item") 'hash-table))
    ("esc"
     (list (concat "[" (mapconcat #'identity
                                 (make-list 1000 "\"日本語\\n\\\"𐐷\\\\\"") ",") "]")
           (make-vector 1000 "日本語\n\"𐐷\\") 'hash-table))
    ((or "hash" "alist" "plist" "lsp")
     (let* ((type (if (member corpus '("lsp" "hash")) 'hash-table (intern corpus)))
            (lsp (equal corpus "lsp"))
            (count (if lsp 4096 1000))
            (detail (if lsp (make-string 208 ?x) "text"))
            (child (pcase type
                     ('hash-table
                      (let ((object (make-hash-table :test 'equal)))
                        (puthash "detail" detail object)
                        object))
                     ('alist (list (cons 'detail detail)))
                     ('plist (list :detail detail))))
            (element (pcase type
                       ('hash-table
                        (let ((object (make-hash-table :test 'equal)))
                          (puthash "item" child object)
                          (puthash "rank" 42 object)
                          object))
                       ('alist (list (cons 'item child) (cons 'rank 42)))
                       ('plist (list :item child :rank 42))))
            (record (concat "{\"item\":{\"detail\":\"" detail "\"},\"rank\":42}"))
            (array (make-vector count element))
            (text (concat "[" (mapconcat #'identity (make-list count record) ",") "]")))
       (if lsp
           (let ((message (make-hash-table :test 'equal)))
             (puthash "jsonrpc" "2.0" message)
             (puthash "id" 17 message)
             (puthash "result" array message)
             (list (concat "{\"jsonrpc\":\"2.0\",\"id\":17,\"result\":" text "}")
                   message type))
         (list text array type))))
    (_ (error "Unknown JSON corpus %S" corpus))))

(defun selfgate-json1-equal (a b)
  "Compare JSON representations A and B, including nested hash tables."
  (cond
   ((hash-table-p b)
    (and (hash-table-p a) (= (hash-table-count a) (hash-table-count b))
         (let ((same t))
           (maphash (lambda (key value)
                      (unless (selfgate-json1-equal (gethash key a) value)
                        (setq same nil)))
                    b)
           same)))
   ((vectorp b)
    (and (vectorp a) (= (length a) (length b))
         (let ((i 0))
           (while (and (< i (length b))
                       (selfgate-json1-equal (aref a i) (aref b i)))
             (setq i (1+ i)))
           (= i (length b)))))
   (t (equal a b))))

(defvar selfgate-json1-wall-time nil)

(defun selfgate-json1-workload (operation corpus n)
  "Run OPERATION on CORPUS N times and check the first and last results."
  (let* ((fixture (selfgate-json1-fixture corpus))
         (text (nth 0 fixture))
         (value (nth 1 fixture))
         (type (nth 2 fixture))
         (parse (memq operation '(parse buffer)))
         (loop (byte-compile
                (pcase operation
                  ('parse '(lambda (n text type)
                             (let (result)
                               (dotimes (_ n result)
                                 (setq result (json-parse-string text :object-type type))))))
                  ('buffer '(lambda (n start type)
                              (let (result)
                                (dotimes (_ n result)
                                  (goto-char start)
                                  (setq result (json-parse-buffer :object-type type))))))
                  ('serialize '(lambda (n value _type)
                                 (let (result)
                                   (dotimes (_ n result)
                                     (setq result (json-serialize value))))))
                  ('insert '(lambda (n value _type)
                              (dotimes (_ n)
                                (erase-buffer)
                                (json-insert value)))))))
         (check (lambda (result)
                  (let ((actual (if parse result (json-parse-string result :object-type type))))
                    (unless (selfgate-json1-equal actual value)
                      (error "Wrong result from %S on %s" operation corpus))))))
    (with-temp-buffer
      (when (eq operation 'buffer)
        (insert "prefix" text " suffix")
        (narrow-to-region 7 (point-max))
        ;; Leave the gap within the document.
        (goto-char (+ 7 (/ (length text) 2)))
        (insert "x")
        (delete-region (1- (point)) (point)))
      (let* ((input (pcase operation ('buffer 7) ('parse text) (_ value)))
             (check-result
              (lambda (result)
                (funcall check (if (eq operation 'insert) (buffer-string) result))
                (when (and (eq operation 'buffer) (/= (point) (+ 7 (length text))))
                  (error "Wrong buffer point on %s" corpus)))))
        (funcall check-result (funcall loop 1 input type))
        (if selfgate-json1-wall-time
            (let ((best nil)
                  (gc-cons-threshold (* 64 1024 1024)))
              (dotimes (_ 3)
                (garbage-collect)
                (let* ((start (float-time))
                       (result (funcall loop n input type))
                       (elapsed (/ (* 1000.0 (- (float-time) start)) n)))
                  (funcall check-result result)
                  (setq best (if best (min best elapsed) elapsed))))
              (princ (format "%s\t%s\t%d\t%.6f\n" operation corpus (string-bytes text) best)))
          ;; One extra checked call in each sample keeps the checks paired.
          (funcall check-result (funcall loop (1+ n) input type))
          (princ "IR-ROW-COMPLETE\n"))))))

(defvar selfgate-json1-operations
  '(("jp1" . parse) ("jb1" . buffer) ("js1" . serialize) ("ji1" . insert)))

(defvar selfgate-json1-cases
  '(("num" . 12) ("str" . 12) ("hash" . 10) ("alist" . 10) ("plist" . 10)
    ("esc" . 8) ("lsp" . 3)))

(defun selfgate-json1-time ()
  "Print best of three timings in milliseconds from byte-compiled callers."
  (let ((selfgate-json1-wall-time t))
    (dolist (operation selfgate-json1-operations)
      (dolist (case selfgate-json1-cases)
        (selfgate-json1-workload (cdr operation) (car case) (cdr case))))))

(let ((row (getenv "SELFGATE_ROW")))
  (when row
    (dolist (operation selfgate-json1-operations)
      (dolist (case selfgate-json1-cases)
        (when (equal row (concat (car operation) "-" (car case)))
          (let ((op (cdr operation)) (corpus (car case)))
            (defalias (intern (concat "selfgate-" row))
              (lambda (n) (selfgate-json1-workload op corpus n)))))))))
