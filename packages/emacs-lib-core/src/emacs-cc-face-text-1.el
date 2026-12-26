;;; emacs-cc-face-text-1.el --- Face text-property compatibility -*- lexical-binding: t; -*-

(defun emacs-cc-face-text-1--combine (face old append)
  "Combine FACE with the existing face OLD, respecting APPEND."
  (cond
   ((eq face old) old)
   ((and (consp old) (not (keywordp (car old))))
    (if append (append old (list face)) (cons face old)))
   (append (list old face))
   (t (list face old))))

;; `add-face-text-property' is native (`nl_tpw_run'); this is its Lisp
;; reference, which the native writer calls for every case it declines.
(unless (fboundp 'nelisp--tpw-fac)
  (defun nelisp--tpw-fac (&rest arguments)
    "Add FACE to the face property from START to END in OBJECT."
    (let ((count (length arguments)))
      (unless (<= 3 count 5)
        (signal 'wrong-number-of-arguments
                (list 'add-face-text-property count))))
    (let* ((start (nth 0 arguments))
           (end (nth 1 arguments))
           (face (nth 2 arguments))
           (append (nth 3 arguments))
           (object (nth 4 arguments)))
      (unless (or (integerp start) (markerp start))
        (signal 'wrong-type-argument (list 'integer-or-marker-p start)))
      (unless (or (integerp end) (markerp end))
        (signal 'wrong-type-argument (list 'integer-or-marker-p end)))
      (let* ((bounds
              (cond
               ((stringp object) (cons 0 (length object)))
               ((or (null object) (bufferp object))
                (with-current-buffer (or object (current-buffer))
                  (cons (point-min) (point-max))))
               (t (signal 'wrong-type-argument
                          (list 'buffer-or-string-p object)))))
             (lower (car bounds))
             (upper (cdr bounds)))
        ;; GNU answers nil for an empty range wherever it lies.
        (unless (or (= start end)
                    (and (<= lower start upper) (<= lower end upper)))
          (signal 'args-out-of-range (list start end))))
      (when (> start end)
        (let ((old-start start))
          (setq start end end old-start)))
      ;; A plain string with no intervals has no face to combine.
      ;; For a single character we can inspect its plist directly.
      ;; Retain the public readers for managed strings and mixed runs.
      (if (and (stringp object) (integerp start) (integerp end) (< start end)
               (fboundp 'nelisp--tp-get-intervals)
               (not (and (boundp 'emacs-buffer--string-state)
                         (gethash object emacs-buffer--string-state)))
               (let ((root (nelisp--tp-get-intervals object)))
                 (or (null root)
                     (and (= end (1+ start))
                          (not (plist-member (nelisp--tp-plist-at start root) 'face))))))
          (put-text-property start end 'face face object)
        (if (and (fboundp 'nelisp--tp-face-combine)
                 (not (and (stringp object) (boundp 'emacs-buffer--string-state)
                           (gethash object emacs-buffer--string-state))))
            ;; GNU add_text_properties_1 with a set_type: one combination per
            ;; interval with a fresh list, done by the interval walk of the `add'
            ;; mutation (its VALUE says append or prepend).  Strings that carry
            ;; managed runs keep the per-run loop below, which is the only
            ;; one that also updates those runs.
            (nelisp--tp-mutate 'add start end (list 'face face)
                               (if append 'append 'prepend) object)
        (let ((position start))
          (while (< position end)
            (let* ((next (if (and (integerp position) (integerp end)
                                   (= (1+ position) end))
                              end
                            (or (next-property-change position object end) end)))
                   (present (plist-member
                            (if (fboundp 'emacs-buffer-builtins--text-properties-at-private)
                                (emacs-buffer-builtins--text-properties-at-private
                                 position object)
                              (text-properties-at position object))
                            'face))
                   (value (if present
                              (emacs-cc-face-text-1--combine
                               face (cadr present) append)
                            face)))
              (put-text-property position next 'face value object)
              (setq position next))))))
      nil)))

(provide 'emacs-cc-face-text-1)
;;; emacs-cc-face-text-1.el ends here
