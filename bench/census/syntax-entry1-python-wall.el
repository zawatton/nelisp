;;; syntax-entry1-python-wall.el --- Fresh-process syntax workloads -*- lexical-binding: t; -*-

(require 'bytecomp)

(defun syntax-census-fontify-japanese-fixture ()
  "Insert the Japanese Emacs Lisp fontification fixture."
  (dotimes (i 8)
    (insert (format "(defun 日本語試験-%d (x)\n  ;; 日本語の構文と書式を調べる。\n  (list \"漢字変換の文字列\"\n" i))
    (dotimes (_ 53)
      (insert "   (1+ (min x 9))\n"))
    (insert "   ))\n")))

(defun syntax-census-face-spans ()
  "Return the buffer's face intervals for parity checking."
  (let ((pos (point-min))
        (limit (point-max))
        spans)
    (while (< pos limit)
      (let ((next (next-single-property-change pos 'face nil limit)))
        (push (list pos next (get-text-property pos 'face)) spans)
        (setq pos next)))
    (nreverse spans)))

(let* ((case-name (intern (or (getenv "SYNTAX_CENSUS_WALL_CASE")
                              (error "Set SYNTAX_CENSUS_WALL_CASE"))))
       (python-case (memq case-name '(indent ppss-max ppss-20)))
       positions form)
  (when python-case
    (require 'python))
  (with-temp-buffer
    (when python-case
      (insert-file-contents
       (or (getenv "SYNTAX_CENSUS_FIXTURE") (error "Set SYNTAX_CENSUS_FIXTURE")))
      (when (eq case-name 'indent)
        (goto-char (point-min))
        (forward-line (string-to-number (or (getenv "SYNTAX_CENSUS_LINES") "1500")))
        (delete-region (point) (point-max)))
      (python-mode))
    (pcase case-name
      ('indent
       (setq form '(progn (indent-region (point-min) (point-max)) nil)))
      ('ppss-max
       (syntax-ppss-flush-cache (point-min))
       (setq form '(syntax-ppss (point-max))))
      ('ppss-20
       (syntax-ppss-flush-cache (point-min))
       (dotimes (i 20)
         (push (+ (point-min) (/ (* (1+ i) (buffer-size)) 20)) positions))
       (setq positions (nreverse positions)
             form '(mapcar #'syntax-ppss targets)))
      ('fontify-jp
       (syntax-census-fontify-japanese-fixture)
       (emacs-lisp-mode)
       (setq font-lock-fontified nil)
       (syntax-ppss-flush-cache (point-min))
       (setq form '(progn (font-lock-ensure) nil)))
      (_ (error "Unknown syntax census workload %s" case-name)))
    (let* ((step (byte-compile `(lambda (targets) ,form)))
           (inhibit-message t)
           (start (float-time))
           (result (funcall step positions))
           (seconds (- (float-time) start)))
      (when (eq case-name 'fontify-jp)
        (setq result (secure-hash 'sha256
                                  (prin1-to-string (syntax-census-face-spans)))))
      (prin1 (list case-name seconds (buffer-size)
                   (secure-hash 'sha256
                                (encode-coding-string (buffer-string) 'utf-8-unix))
                   result))
      (terpri))))
