;;; reader-labels-bench.el --- synthetic print-circle read timing -*- lexical-binding: t; -*-

;; With GNU Emacs 31.1, set READER_LABEL_BENCH_GENERATE=1 and load
;; this file to generate the corpus. Then load it with the same directory
;; and size under each runtime. READER_LABEL_BENCH_REPEATS defaults to 5.
(let* ((directory (getenv "READER_LABEL_BENCH_DIR"))
       (size (string-to-number (getenv "READER_LABEL_BENCH_SIZE")))
       (file (expand-file-name (format "reader-labels-%d.el" size) directory))
       (print-circle t)
       (print-length nil)
       (print-level nil))
  (if (getenv "READER_LABEL_BENCH_GENERATE")
      (let (nodes references)
        (dotimes (i size)
          (let ((node (list :id i :title (format "Synthetic headline %d" i)
                            :text (format "Synthetic org element payload %d" i))))
            (when (= (% i 11) 0) (setcdr (last node) node))
            (push node nodes)
            (push (list :id i :vector (make-vector 6 node)
                        :conses (list node node node node))
                  references)))
        (with-temp-file file (prin1 (list (nreverse nodes) (nreverse references)) (current-buffer))))
    (with-temp-buffer
      (insert-file-contents-literally file)
      (let ((text (buffer-string))
            (repeats (string-to-number (or (getenv "READER_LABEL_BENCH_REPEATS") "5")))
            (readers (if (getenv "READER_LABEL_BENCH_PROFILE") '(string) '(string buffer))))
        (dolist (source readers)
          (let (samples result)
            (dotimes (_ repeats)
              (goto-char (point-min))
              (garbage-collect)
              (let ((start (float-time)))
                (setq result (if (eq source 'string)
                                 (car (read-from-string text))
                               (read (current-buffer))))
                (push (- (float-time) start) samples)))
            (let ((same (or (getenv "READER_LABEL_BENCH_PROFILE")
                            (string= text (prin1-to-string result)))))
              (princ (format "%d %d %s %.6f %s\n"
                             size (length text) source
                             (nth (/ repeats 2) (sort samples #'<))
                             (if same 'identical 'different))))))))))
