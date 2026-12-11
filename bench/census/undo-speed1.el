;;; undo-speed1.el --- Undo recording and replay census -*- lexical-binding: t; -*-

;; Load in GNU Emacs 31.1 (-Q --batch) or in the reinitialized NeLisp
;; runtime dump.  UNDO_CENSUS=premise runs the paired trip counts (3/30).
;; UNDO_CENSUS=limits prints history counts around an explicit GC.
;; The default measures single edits and groups of primitive undo records.
;; TIME values are microseconds per edit, record, or full premise step.
;; Subtract the undo-disabled measurement to estimate recording overhead.

(require 'bytecomp)

(defun undo-census-timed (label n form)
  (let ((step (byte-compile form)))
    (unless (byte-code-function-p step) (error "Expected bytecode for %s" label))
    (let* ((start (current-time))
           (value (funcall step))
           (elapsed (float-time (time-subtract (current-time) start))))
      (princ (format "TIME %s %.3f\n" label (/ (* elapsed 1e6) n)))
      value)))

(defun undo-census-premise-trip (n)
  (let* ((buffer (generate-new-buffer "eo2u"))
         (inhibit-message t)
         (step (byte-compile
                '(lambda (buffer)
                   (with-current-buffer buffer
                     (buffer-enable-undo)
                     (goto-char (point-min))
                     (dotimes (_ 200) (insert "x") (undo-boundary))
                     (let ((last-command nil)) (undo 200))
                     (buffer-size))))))
    (unless (byte-code-function-p step) (error "Expected bytecode for the premise"))
    (with-current-buffer buffer
      (buffer-enable-undo)
      (dotimes (k 3000) (insert (format "row %d 日本語\n" k))))
    (let ((start (current-time)) result)
      (dotimes (_ n) (setq result (funcall step buffer)))
      (let ((elapsed (float-time (time-subtract (current-time) start))))
        (princ (format "PREMISE-SIZE %d %d\n" n result))
        (kill-buffer buffer)
        elapsed))))

(defun undo-census-premise ()
  (let* ((short (undo-census-premise-trip 3))
         (long (undo-census-premise-trip 30)))
    (princ (format "TIME premise %.3f\n" (/ (* (- long short) 1e6) 27)))))

(defun undo-census-edit (edit count enabled markers)
  (with-temp-buffer
    (insert (make-string (* 3 count) ?x))
    (let (keep)
      (dotimes (index markers)
        (push (copy-marker (+ count 2 index)) keep))
      (when enabled (buffer-enable-undo))
      (goto-char 1)
      (let ((result
             (undo-census-timed
              (format "%s-%s-%d" edit (if enabled "on" "off") markers)
              count
              (list 'lambda nil
                    (list 'dotimes (list '_ count)
                          (pcase edit
                            ('insert '(insert "x"))
                            ('delete '(delete-region 1 2))
                            ('pair '(progn (insert "x") (delete-region 1 2)))))
                    '(buffer-size)))))
        (unless (and (= result (* count (pcase edit ('insert 4) ('delete 2) ('pair 3))))
                     (or (not keep)
                         (= (marker-position (car keep))
                            (+ count markers 1
                               (pcase edit ('insert count) ('delete (- count)) ('pair 0))))))
          (error "Unexpected edit result"))))))

(defun undo-census-primitive (kind count)
  (with-temp-buffer
    (insert (make-string (+ count 2) ?x))
    (goto-char 1)
    (let ((records nil))
      (dotimes (index count)
        (push (pcase kind
                ('point (+ 1 (% index 2)))
                ('insert (cons 1 2))
                ('delete (cons "x" 1))
                ('property (cons nil (cons 'face (cons (if (zerop (% index 2)) 'bold 'italic) '(1 . 2)))))
                ('modified (cons t (visited-file-modtime)))
                ('apply (list 'apply 'ignore)))
              records))
      (unless (null (undo-census-timed
                     (format "primitive-%s" kind) count
                     (list 'lambda nil (list 'primitive-undo 1 (list 'quote records)))))
        (error "Undo left records")))))

(defun undo-census-marker-replay (count)
  (with-temp-buffer
    (insert "suffix")
    (goto-char 1)
    (let ((records nil))
      (dotimes (_ count)
        (push (cons (copy-marker 1) -1) records))
      (push (cons "xy" 1) records)
      (unless (null (undo-census-timed
                     "primitive-marker" count
                     (list 'lambda nil (list 'primitive-undo 1 (list 'quote records)))))
        (error "Undo left marker records"))
      (unless (= (marker-position (caadr records)) 2)
        (error "Undo did not restore markers")))))

(defun undo-census-limits ()
  (with-temp-buffer
    (buffer-enable-undo)
    (funcall
     (byte-compile
      '(lambda ()
         (dotimes (k 200000)
           (insert "x")
           (when (zerop (% k 3)) (undo-boundary))))))
    (let ((before (length buffer-undo-list)))
      (garbage-collect)
      (princ (format "TRUNCATE %d %d %S\n" before (length buffer-undo-list)
                     (list undo-limit undo-strong-limit undo-outer-limit))))))

(let ((gc-cons-threshold most-positive-fixnum)
      (gc-cons-percentage 100.0))
  (pcase (getenv "UNDO_CENSUS")
    ("premise" (undo-census-premise))
    ("limits" (undo-census-limits))
    (_
     (princ (format "TIER primitive-undo %s\n" (byte-code-function-p (symbol-function 'primitive-undo))))
     (undo-census-timed "modified-flag" 60000
                        '(lambda ()
                           (let (modified)
                             (dotimes (_ 60000)
                               (setq modified (buffer-modified-p)))
                             modified)))
     (dolist (enabled '(nil t))
       (undo-census-edit 'insert 3000 enabled 0)
       (dolist (markers '(0 10 100 1000))
         (undo-census-edit 'delete 1200 enabled markers)
         (undo-census-edit 'pair 1200 enabled markers)))
     (dolist (kind '(point insert delete property modified apply))
       (undo-census-primitive kind 3000))
     (undo-census-marker-replay 1000)))
  (princ "CENSUS-COMPLETE\n"))
