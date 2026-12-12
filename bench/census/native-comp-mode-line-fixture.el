;;; native-comp-mode-line-fixture.el --- Owner-free deferred JIT workload -*- lexical-binding: t; -*-

;; Compile with GNU 31.1 for cross-runtime comparisons. The definition macro
;; emits fifty separately named byte-code functions with mode-line-like calls.
(defvar-local ncml-fixture-prefix "buffer")
(defconst ncml-fixture-frame-parameter 'ncml-fixture-tag)

(defmacro ncml--define-segment (index branch)
  (let* ((name (intern (format "ncml-fixture-segment-%02d" index)))
         (suffix-form
          (cond ((eq branch 'condition-case)
                 '(condition-case nil
                      (number-to-string (/ (1+ n) (if (= (% n 7) 0) 0 1)))
                    (arith-error "zero")))
                ((eq branch 'cond)
                 '(cond ((zerop (% value 3)) "idle")
                        ((> value 20) "active")
                        (t "ready")))
                ((eq branch 'if)
                 '(if (zerop (% value 2)) "even" "odd"))
                ((eq branch 'nested)
                 '(if (< value 10) "low"
                    (if (> value 40) "high" "mid")))
                ((eq branch 'when)
                 '(if (= (length prefix) 0) "empty" "set")))))
    `(defun ,name (n buffer frame)
       ,(format "Mode-line segment %02d." index)
       (let* ((prefix (buffer-local-value 'ncml-fixture-prefix buffer))
              (frame-tag (or (frame-parameter frame ncml-fixture-frame-parameter)
                             "frame"))
              (value (+ n ,index))
              (suffix ,suffix-form)
              (payload (format "%s:%02d:%s:%s"
                               prefix value frame-tag suffix))
              (text (concat payload ":" (if (> n 0) "hot" "cold"))))
         (when (= (% (+ n ,index) 5) 0)
           (setq text (concat text ":tick")))
         (propertize text
                     'face (if (= (% (+ n ,index) 2) 0)
                               'mode-line-emphasis 'mode-line)
                     'help-echo (concat "segment-" ,(format "%02d" index)
                                        ":" frame-tag))))))

(ncml--define-segment 0 condition-case)
(ncml--define-segment 1 if)
(ncml--define-segment 2 nested)
(ncml--define-segment 3 when)
(ncml--define-segment 4 cond)
(ncml--define-segment 5 if)
(ncml--define-segment 6 if)
(ncml--define-segment 7 nested)
(ncml--define-segment 8 when)
(ncml--define-segment 9 cond)
(ncml--define-segment 10 nested)
(ncml--define-segment 11 if)
(ncml--define-segment 12 nested)
(ncml--define-segment 13 when)
(ncml--define-segment 14 cond)
(ncml--define-segment 15 when)
(ncml--define-segment 16 if)
(ncml--define-segment 17 nested)
(ncml--define-segment 18 when)
(ncml--define-segment 19 cond)
(ncml--define-segment 20 cond)
(ncml--define-segment 21 if)
(ncml--define-segment 22 nested)
(ncml--define-segment 23 when)
(ncml--define-segment 24 cond)
(ncml--define-segment 25 if)
(ncml--define-segment 26 if)
(ncml--define-segment 27 nested)
(ncml--define-segment 28 when)
(ncml--define-segment 29 cond)
(ncml--define-segment 30 nested)
(ncml--define-segment 31 if)
(ncml--define-segment 32 nested)
(ncml--define-segment 33 when)
(ncml--define-segment 34 cond)
(ncml--define-segment 35 when)
(ncml--define-segment 36 if)
(ncml--define-segment 37 nested)
(ncml--define-segment 38 when)
(ncml--define-segment 39 cond)
(ncml--define-segment 40 cond)
(ncml--define-segment 41 if)
(ncml--define-segment 42 nested)
(ncml--define-segment 43 when)
(ncml--define-segment 44 cond)
(ncml--define-segment 45 if)
(ncml--define-segment 46 if)
(ncml--define-segment 47 nested)
(ncml--define-segment 48 when)
(ncml--define-segment 49 cond)

(defconst ncml-fixture-segments
  (list
   #'ncml-fixture-segment-00
   #'ncml-fixture-segment-01
   #'ncml-fixture-segment-02
   #'ncml-fixture-segment-03
   #'ncml-fixture-segment-04
   #'ncml-fixture-segment-05
   #'ncml-fixture-segment-06
   #'ncml-fixture-segment-07
   #'ncml-fixture-segment-08
   #'ncml-fixture-segment-09
   #'ncml-fixture-segment-10
   #'ncml-fixture-segment-11
   #'ncml-fixture-segment-12
   #'ncml-fixture-segment-13
   #'ncml-fixture-segment-14
   #'ncml-fixture-segment-15
   #'ncml-fixture-segment-16
   #'ncml-fixture-segment-17
   #'ncml-fixture-segment-18
   #'ncml-fixture-segment-19
   #'ncml-fixture-segment-20
   #'ncml-fixture-segment-21
   #'ncml-fixture-segment-22
   #'ncml-fixture-segment-23
   #'ncml-fixture-segment-24
   #'ncml-fixture-segment-25
   #'ncml-fixture-segment-26
   #'ncml-fixture-segment-27
   #'ncml-fixture-segment-28
   #'ncml-fixture-segment-29
   #'ncml-fixture-segment-30
   #'ncml-fixture-segment-31
   #'ncml-fixture-segment-32
   #'ncml-fixture-segment-33
   #'ncml-fixture-segment-34
   #'ncml-fixture-segment-35
   #'ncml-fixture-segment-36
   #'ncml-fixture-segment-37
   #'ncml-fixture-segment-38
   #'ncml-fixture-segment-39
   #'ncml-fixture-segment-40
   #'ncml-fixture-segment-41
   #'ncml-fixture-segment-42
   #'ncml-fixture-segment-43
   #'ncml-fixture-segment-44
   #'ncml-fixture-segment-45
   #'ncml-fixture-segment-46
   #'ncml-fixture-segment-47
   #'ncml-fixture-segment-48
   #'ncml-fixture-segment-49
   ))

(defun ncml-fixture-render (n buffers frame)
  "Render every segment for N and both buffer-local contexts."
  (let ((segments ncml-fixture-segments)
        (index 0)
        pieces)
    (dolist (segment segments)
      (push (funcall segment n (nth (% index 2) buffers) frame) pieces)
      (setq index (1+ index)))
    (apply #'concat (nreverse pieces))))

(defun ncml-fixture-canonical-output (text)
  "Return TEXT and every character's mode-line properties in stable order."
  (let ((index 0)
        (properties nil))
    (while (< index (length text))
      (push (list (aref text index)
                  (get-text-property index 'face text)
                  (get-text-property index 'help-echo text))
            properties)
      (setq index (1+ index)))
    (list (substring-no-properties text) (nreverse properties))))

(provide 'native-comp-mode-line-fixture)
;;; native-comp-mode-line-fixture.el ends here
