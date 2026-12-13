;;; emacs-cc-face-text-1.el --- Face text-property compatibility -*- lexical-binding: t; -*-

(defun emacs-cc-face-text-1--combine (face old append)
  "Combine FACE with the existing face OLD, respecting APPEND."
  (cond
   ((eq face old) old)
   ((and (consp old) (not (keywordp (car old))))
    (if append (append old (list face)) (cons face old)))
   (append (list old face))
   (t (list face old))))

(defun emacs-cc-face-text-1--put-string-span (start end face append string)
  "Set FACE on a single native string interval if it covers START..END."
  (when (and (boundp 'nelisp--tp-string-properties)
             (or (not (boundp 'emacs-buffer--string-state))
                 (not (gethash string emacs-buffer--string-state))))
    (let* ((root (gethash string nelisp--tp-string-properties))
           (node (and root (nelisp--tp-find root start))))
      (when (or (null root) (<= end (+ nelisp--tp-fs (aref node 2))))
        (let ((old (and node (nelisp--tp-pl-find (aref node 3) 'face))))
          (nelisp--tp-apply-mutation
           'put string root start end 'face
           (if old (emacs-cc-face-text-1--combine face (cadr old) append) face)))
        t))))

(unless (fboundp 'add-face-text-property)
  (defun add-face-text-property (&rest arguments)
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
        (unless (and (<= lower start upper) (<= lower end upper))
          (signal 'args-out-of-range (list start end))))
      (when (> start end)
        (let ((old-start start))
          (setq start end end old-start)))
      ;; A plain string with no intervals has no face to combine.
      ;; For a single character we can inspect its plist directly.
      ;; Try one native interval, then use public readers for managed strings and mixed runs.
      (if (and (stringp object) (integerp start) (integerp end) (< start end)
               (fboundp 'nelisp--tp-get-intervals)
               (not (and (boundp 'emacs-buffer--string-state)
                         (gethash object emacs-buffer--string-state)))
               (let ((root (nelisp--tp-get-intervals object)))
                 (or (null root)
                     (and (= end (1+ start))
                          (not (plist-member (nelisp--tp-plist-at start root) 'face))))))
          (put-text-property start end 'face face object)
        (unless (and (stringp object) (integerp start) (integerp end) (< start end)
                     (emacs-cc-face-text-1--put-string-span start end face append object))
          (let ((position start))
            (while (< position end)
              (let* ((next (if (and (integerp position) (integerp end)
                                     (= (1+ position) end))
                                end
                              (or (next-property-change position object end) end)))
                     (present (plist-member (text-properties-at position object) 'face))
                     (value (if present
                                (emacs-cc-face-text-1--combine
                                 face (cadr present) append)
                              face)))
                (put-text-property position next 'face value object)
                (setq position next))))))
      nil)))

(provide 'emacs-cc-face-text-1)
;;; emacs-cc-face-text-1.el ends here
