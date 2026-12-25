;;; par-hashsort1-sort.el --- Sort run merging and comparison fallbacks -*- lexical-binding: t; -*-

(require 'seq)

(defun par-hashsort1-sort-print (&rest values)
  (prin1 values)
  (terpri))

(let* ((items (mapcar (lambda (i) (cons (mod (* i 73) 29) i))
                      (number-sequence 0 192)))
       (trace (list 0 0))
       (less (byte-compile
              (lambda (a b)
                (setcar trace (1+ (car trace)))
                (setcar (cdr trace)
                        (mod (+ (* (cadr trace) 65599) (* a 257) b) 1000000007))
                (> a b))))
       (sorted (sort items :lessp less :key #'car)))
  (par-hashsort1-sort-print 'calls (car trace) (cadr trace))
  (par-hashsort1-sort-print
   'stability
   (mapcar #'cdr (seq-filter (lambda (x) (= (car x) 9)) sorted))
   (mapcar #'cdr (seq-filter (lambda (x) (= (car x) 9))
                            (sort (vconcat items) :key #'car :reverse t)))))

(let* ((input (mapcar (lambda (i) (if (= (mod i 2) 0) (- i) (+ i 0.5)))
                      (number-sequence 0 92)))
       (sorted (sort (vconcat input) #'<)))
  (par-hashsort1-sort-print 'mixed (= (aref sorted 0) -92)
                           (= (aref sorted 92) 91.5)
                           (= (aref sorted 46) 0)))

(let* ((items (vconcat (mapcar (lambda (i) (format "%03d" (mod (* i 73) 101)))
                              (number-sequence 0 100))))
       (sorted (sort items #'string<)))
  (par-hashsort1-sort-print 'strings (aref sorted 0) (aref sorted 49)
                           (aref sorted 100) (eq items sorted)))

(let* ((words (mapcar (lambda (i)
                       (let ((name (format "%03d" (mod (* i 73) 101))))
                         (if (= (mod i 3) 0) (make-symbol name) name)))
                     (number-sequence 0 100)))
       (sorted (sort words :lessp #'string<)))
  (par-hashsort1-sort-print 'string-designators
                           (mapcar (lambda (s) (if (symbolp s) (symbol-name s) s))
                                   (list (nth 0 sorted) (nth 49 sorted) (nth 100 sorted)))))

(let* ((items (number-sequence 160 0 -1))
       (saved (copy-sequence items))
       (calls 0))
  (condition-case e
      (sort items (lambda (a b)
                    (setq calls (1+ calls))
                    (when (= calls 80) (error "predicate failed"))
                    (< a b)))
    (error (par-hashsort1-sort-print e calls (equal items saved)))))

(let* ((runner (byte-compile '(lambda (xs) (sort xs #'<))))
       (orig (symbol-function '<))
       (numbers (number-sequence 90 1 -1)))
  (unwind-protect
      (progn (fset '< (lambda (_a _b) nil))
             (par-hashsort1-sort-print 'live-predicate
                                      (equal (funcall runner numbers)
                                             (number-sequence 90 1 -1))))
    (fset '< orig)))

(let ((items (vector 5 4 3 2 1)) (first t))
  (sort items (lambda (a b)
                (when first (setq first nil) (aset items 4 100))
                (< a b)))
  (par-hashsort1-sort-print 'predicate-mutates-vector items))

(let ((items (vector 5 4 3 2 1)) (first t))
  (sort items :in-place t :reverse t :lessp #'<
        :key (lambda (x)
               (when first (setq first nil) (aset items 4 100))
               x))
  (par-hashsort1-sort-print 'key-mutates-reversed-vector items))

(let ((items (vconcat (mapcar (lambda (i) (mod (* i 57) 151))
                              (number-sequence 0 150))))
      (calls (list 0)))
  (condition-case e
      (sort items (byte-compile
                   (lambda (a b)
                     (setcar calls (1+ (car calls)))
                     (when (= (car calls) 600) (error "merge failed"))
                     (< a b))))
    (error (par-hashsort1-sort-print 'vector-error e (car calls) items))))

(let ((items (list 5 4 3 2 1)) (first t))
  (par-hashsort1-sort-print
   'predicate-mutates-list
   (sort items (lambda (a b)
                 (when first (setq first nil) (setcdr items nil))
                 (< a b)))))

(let* ((items (number-sequence 90 1 -1))
       (runner (byte-compile '(lambda (xs) (sort xs #'<))))
       (around (lambda (next sequence &rest args)
                 (if (eq sequence items) 'advice-called (apply next sequence args)))))
  (unwind-protect
      (progn (advice-add 'sort :around around)
             (par-hashsort1-sort-print 'public-sort-advice (funcall runner items)))
    (advice-remove 'sort around)))

(require 'sort)
(with-temp-buffer
  (insert "header\n")
  (let ((beg (point)) (sort-fold-case t))
    (dotimes (i 96)
      (let ((start (point)))
        (insert (if (zerop (% i 2)) "b\n" "A\n"))
        (put-text-property start (1+ start) 'par-hashsort1-line i)))
    (let ((end (point)))
      (insert "footer\n")
      (goto-char (point-min))
      (looking-at "header")
      (let ((match (match-data t)))
        (sort-lines nil beg end)
        (par-hashsort1-sort-print
         'sort-lines (point) (equal match (match-data t))
         (buffer-substring-no-properties beg (+ beg 2))
         (get-text-property beg 'par-hashsort1-line)
         (buffer-substring-no-properties (+ beg 96) (+ beg 98))
         (get-text-property (+ beg 96) 'par-hashsort1-line)
         (buffer-substring-no-properties end (point-max)))))))

(let* ((numbers (number-sequence 0 1023))
       (items (vconcat (seq-filter (lambda (x) (zerop (% x 2))) numbers)
                       (seq-filter (lambda (x) (= (% x 2) 1)) numbers)))
       (calls 0))
  (condition-case e
      (sort items (lambda (a b)
                    (setq calls (1+ calls))
                    (when (= calls 1100) (error "large merge failed"))
                    (< a b)))
    (error (par-hashsort1-sort-print
            'large-vector-error e calls
            (equal (sort (copy-sequence items) #'<) (vconcat numbers))))))

(let ((function (make-symbol "identity")))
  (fset function (lambda (x) (- x)))
  (par-hashsort1-sort-print 'key-uninterned-name
                           (sort '(3 1 2) :key function)))
