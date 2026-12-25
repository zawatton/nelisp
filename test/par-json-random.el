;;; par-json-random.el --- random documents both ways, truncation, GC  -*- lexical-binding: t; -*-

(defvar par-jr-seed 20261225)
(defun par-jr-rand (n)
  (setq par-jr-seed (logand (+ (* par-jr-seed 1103515245) 12345) #x7fffffff))
  (% (ash par-jr-seed -7) n))

(defconst par-jr-pieces
  ["a" "xyz" " " "\"" "\\" "\n" "\t" "\0" "\x1f" "/" "é" "€" "日本語" "テキスト" "😀" "0123456789abcdef"])

(defun par-jr-string ()
  (let (parts)
    (dotimes (_ (par-jr-rand 6))
      (push (aref par-jr-pieces (par-jr-rand (length par-jr-pieces))) parts))
    (apply #'concat parts)))

(defun par-jr-value (depth)
  (let ((kind (par-jr-rand (if (< depth 4) 9 6))))
    (cond ((= kind 0) (- (par-jr-rand 2000000) 1000000))
          ((= kind 1) (/ (float (- (par-jr-rand 2000000000) 1000000000))
                         (expt 10.0 (par-jr-rand 25))))
          ((= kind 2) (par-jr-string))
          ((= kind 3) t)
          ((= kind 4) :null)
          ((= kind 5) :false)
          ((= kind 6) (let ((v (make-vector (par-jr-rand 5) 0)))
                        (dotimes (i (length v)) (aset v i (par-jr-value (1+ depth))))
                        v))
          (t (let ((h (make-hash-table :test 'equal)))
               (dotimes (_ (par-jr-rand (if (= (par-jr-rand 20) 0) 40 5)))
                 (puthash (par-jr-string) (par-jr-value (1+ depth)) h))
               h)))))

(defun par-jr-sum (text h)
  (dotimes (i (length text))
    (setq h (logand (+ (* h 31) (aref text i)) #x3fffffff)))
  h)

(defun par-jr-try (text &rest args)
  (condition-case e
      (json-serialize (apply #'json-parse-string text args))
    (error e)))

;; 5,000 documents: serialize, parse in three shapes, serialize again.
(let ((h1 0) (h2 0) (same 0))
  (dotimes (i 5000)
    (let* ((value (vector (par-jr-value 1)))
           (text (json-serialize value))
           (again (par-jr-try text))
           (alist (condition-case e
                      (prin1-to-string (json-parse-string text :object-type 'alist :array-type 'list))
                    (error (prin1-to-string e))))
           (plist (condition-case e
                      (prin1-to-string (json-parse-string text :object-type 'plist))
                    (error (prin1-to-string e)))))
      (setq h1 (par-jr-sum text h1))
      (setq h2 (par-jr-sum plist (par-jr-sum alist h2)))
      (if (equal text again) (setq same (1+ same))))
    (when (= (% i 250) 249)
      (princ (format "doc %d %d %d %d\n" i h1 h2 same)))))

;; 20 documents cut at every byte.
(dotimes (i 20)
  (let* ((text (encode-coding-string
                (json-serialize (vector (par-jr-value 1) (par-jr-string) 1.5e10 -12 t :null))
                'utf-8))
         (h 0))
    (dotimes (n (length text))
      (let ((cut (decode-coding-string (substring text 0 n) 'utf-8)))
        (setq h (par-jr-sum (prin1-to-string (par-jr-try cut)) h))))
    (princ (format "cut %d %d %d\n" i (length text) h))))

;; Collections in the middle of parses must not lose anything.
(let* ((docs (let (l) (dotimes (_ 200) (push (json-serialize (vector (par-jr-value 1))) l)) l))
       (big (concat "[" (mapconcat #'identity docs ",") "]"))
       (ok 0))
  (let ((gc-cons-threshold 2000) (gc-cons-percentage 0.0))
    (dotimes (_ 5)
      (if (equal (json-serialize (json-parse-string big)) big) (setq ok (1+ ok)))
      (garbage-collect)))
  (princ (format "gc %d %d\n" (length big) ok)))
