;;; tprop1-census.el --- Compare text-property primitives -*- lexical-binding: t; -*-

;; GNU: emacs-31.1 -Q --batch -l bench/tprop1-census.el
;; NeLisp: load this file after nemacs-runtime-dump-reinit.
;; Three fresh fixtures per case. Timing includes the byte-compiled loop
;; and excludes fixture construction, compilation, and result checking.

(defvar byte-compile-warnings)
(defconst tprop1-cases
  '((put-text-property (put-text-property p (1+ p) 'tag 'changed object))
    (add-text-properties (add-text-properties p (1+ p) '(tag changed) object))
    (set-text-properties (set-text-properties p (1+ p) '(tag changed) object))
    (remove-text-properties (remove-text-properties p (1+ p) '(tag nil) object))
    (add-face-text-property (add-face-text-property p (1+ p) 'bold nil object))
    (get-text-property (if (eq (get-text-property p 'tag object) 'even) (1+ count) count))
    (text-properties-at (if (eq (cadr (text-properties-at p object)) 'even) (1+ count) count))
    (next-single-property-change (next-single-property-change p 'tag object end))
    (next-property-change (next-property-change p object end))
    (previous-single-property-change (previous-single-property-change p 'tag object start))
    (previous-property-change (previous-property-change p object start))
    (next-single-char-property-change (next-single-char-property-change p 'tag object end))
    (previous-single-char-property-change (previous-single-char-property-change p 'tag object start))
    (next-char-property-change (next-char-property-change p end))
    (previous-char-property-change (previous-char-property-change p start))
    (text-property-any (if (= (+ p 4) (text-property-any p (+ p 8) 'tag 'odd object))
                           (1+ count) count))
    (text-property-not-all (if (= (+ p 4) (text-property-not-all p (+ p 8) 'tag 'even object))
                               (1+ count) count))
    (propertize (propertize input 'sample 'added))))

(defun tprop1-fixture (n object start)
  (dotimes (i n)
    (let ((p (+ start (* 4 i))))
      (put-text-property p (+ p 4) 'tag (if (= (% i 2) 0) 'even 'odd) object))))

(defun tprop1-compile (case)
  (let* ((name (car case))
         (form (cadr case))
         (input '(object start end n input))
         (forward (memq name '(next-single-property-change next-property-change
                               next-single-char-property-change next-char-property-change)))
         (backward (memq name '(previous-single-property-change previous-property-change
                                previous-single-char-property-change previous-char-property-change)))
         (counting (memq name '(get-text-property text-properties-at text-property-any
                                text-property-not-all))))
    (byte-compile
     `(lambda ,input
        ,(cond
          ((eq name 'propertize)
           `(let (result) (dotimes (_ 12) (setq result ,form)) result))
          ((or forward backward)
           `(let ((p ,(if forward 'start 'end)) (sum 0))
              (dotimes (_ n)
                (setq p ,form sum (+ sum p)))
              (cons p sum)))
          ((memq name '(text-property-any text-property-not-all))
           `(let ((p start) (count 0))
              (dotimes (_ (/ n 2) count)
                (setq count ,form p (+ p 8)))))
          (counting
           `(let ((p start) (count 0))
              (dotimes (_ n count) (setq count ,form p (+ p 4)))))
          (t
           `(let ((p (1+ start)))
              (dotimes (_ n)
                ,form
                (setq p (+ p 4))))))))))

(defun tprop1-check (name result object start end n)
  (let ((p (1+ start))
        (last (- end 3)))
    (cond
     ((memq name '(put-text-property add-text-properties set-text-properties
                   remove-text-properties add-face-text-property))
      (let ((prop (if (eq name 'add-face-text-property) 'face 'tag))
            (expected (cond ((eq name 'remove-text-properties) nil)
                            ((eq name 'add-face-text-property) 'bold)
                            (t 'changed))))
        (unless (and (equal (get-text-property p prop object) expected)
                     (equal (get-text-property last prop object) expected)
                     (eq (get-text-property start 'tag object) 'even)
                     (eq (get-text-property (1- end) 'tag object) 'odd))
          (error "Unexpected mutation %S: %S" name (get-text-property p prop object)))))
     ((memq name '(next-single-property-change next-property-change
                   next-single-char-property-change next-char-property-change))
      (unless (equal result (cons end (+ (* n start) (* 2 n (1+ n))))) (error "Unexpected forward walk %S: %S" name result)))
     ((memq name '(previous-single-property-change previous-property-change
                   previous-single-char-property-change previous-char-property-change))
      (unless (equal result (cons start (+ (* n start) (* 2 n (1- n))))) (error "Unexpected backward walk %S: %S" name result)))
     ((eq name 'propertize)
      (unless (and (eq (get-text-property 0 'sample result) 'added)
                   (eq (get-text-property 0 'tag result) 'even)
                   (eq (get-text-property (1- (length result)) 'sample result) 'added)
                   (eq (get-text-property (1- (length result)) 'tag result) 'odd))
        (error "Unexpected propertize result")))
     ((/= result (/ n 2))
      (error "Unexpected lookup %S: %S" name result)))))

(defun tprop1-time (name step n kind)
  (with-temp-buffer
    (let* ((buffer-p (eq kind 'buffer))
           (object (unless buffer-p (make-string (* n 4) ?x)))
           (start (if buffer-p 1 0))
           (end (+ start (* n 4))))
      (when buffer-p (insert (make-string (* n 4) ?x)))
      (tprop1-fixture n object start)
      (let ((input (and (eq name 'propertize)
                        (if buffer-p (buffer-substring start end) object))))
        (garbage-collect)
        (let* ((then (current-time))
               (result (funcall step object start end n input))
               (elapsed (float-time (time-subtract (current-time) then))))
          (tprop1-check name result object start end n)
          elapsed)))))

(defun tprop1-probe ()
  (setq gc-cons-threshold (* 128 1024 1024))
  (princ "object\tintervals\tprimitive\tus/call\n")
  (dolist (kind '(buffer string))
    (dolist (n '(100 1000 10000))
      (dolist (case tprop1-cases)
        (let ((name (car case)))
          (unless (and (eq kind 'string) (memq name '(next-char-property-change
                                                     previous-char-property-change)))
            (let ((step (let ((byte-compile-warnings nil)) (tprop1-compile case)))
                  (best nil)
                  (calls (cond ((eq name 'propertize) 12)
                               ((memq name '(text-property-any text-property-not-all)) (/ n 2))
                               (t n))))
              (unless (byte-code-function-p step)
                (error "Census caller failed to byte-compile: %S" name))
              (dotimes (_ 3)
                (let ((elapsed (tprop1-time name step n kind)))
                  (setq best (if best (min best elapsed) elapsed))))
              (princ (format "%s\t%d\t%s\t%.3f\n" kind n name (/ (* best 1000000) calls))))))))))

(tprop1-probe)
