;;; read-speed.el --- Time public reader streams -*- lexical-binding: t; -*-

;; Prepare once with GNU Emacs 31.1, from the repository root:
;;   mkdir -p /tmp/read-speed
;;   READ_SPEED_DIR=/tmp/read-speed READ_SPEED_MODE=prepare \
;;     emacs-31.1 -Q --batch -l bench/read-speed.el
;; Run the same driver in fresh GNU and NeLisp batches with READ_SPEED_DIR.
;; READ_SPEED_ROW selects one named timing row (for a profiler).
;; READ_SPEED_MODE=verify writes/compares the GNU object and cursor reference.

(defvar read-speed-dir (or (getenv "READ_SPEED_DIR") (error "Set READ_SPEED_DIR")))
(defvar read-speed-row (getenv "READ_SPEED_ROW"))
(defvar read-speed-mode (getenv "READ_SPEED_MODE"))

(defun read-speed-skip (count)
  (concat (format "#@%d " count) (make-string (1- count) ?x) "\037"))

(defun read-speed-micros ()
  (let ((entries (concat "("
                         (mapconcat (lambda (i) (format "(sym%d \"str%d\" %d)" i i i))
                                    (number-sequence 0 299) " ")
                         ")")))
    (list
     (list "symbol" "foo" 10000)
     (list "small-string" "(foo bar 1)" 10000)
     (list "skip-250" (concat (read-speed-skip 250) "foo") 1000)
     (list "skip-250-x12" (concat (apply #'concat (make-list 12 (read-speed-skip 250))) "foo") 200)
     (list "skip-2500" (concat (read-speed-skip 2500) "foo") 200)
     (list "list-300" entries 200)
     (list "skip-then-list" (concat (read-speed-skip 250) entries) 50)
     (list "skip-at-end" (concat (substring entries 0 -1) " "
                                (read-speed-skip 250) ")") 50)
     (list "separator-in-string" (concat (substring entries 0 -1) " " (prin1-to-string (string 31)) ")") 200)
     (list "load-file-name-reference" (concat (substring entries 0 -1) " (#$ . 5))") 200)
     (list "symbols-50" (concat "(" (mapconcat (lambda (i) (format "sym%d" i)) (number-sequence 0 49) " ") ")") 2000)
     (list "symbols-200" (concat "(" (mapconcat (lambda (i) (format "sym%d" i))
                                                (number-sequence 0 199) " ") ")") 1000)
     (list "integers-200" (concat "[" (mapconcat #'number-to-string (number-sequence 0 199) " ") "]") 1000)
     (list "octal-1000" (concat "\"" (apply #'concat (make-list 1000 "\\300")) "\"") 500)
     (list "byte-code" "#[0 \"\\300\\207\" [nil] 1]" 5000))))

(defun read-speed-prepare ()
  (let ((source (expand-file-name "subr-x.el" read-speed-dir))
        (coding-system-for-write 'utf-8-unix)
        paths alist)
    (copy-file "vendor/emacs-lisp/emacs-lisp/subr-x.el" source t)
    (byte-compile-file source)
    (dotimes (i 2000)
      (push (format "/home/user/work/project-%d/cache.el" i) paths)
      (push (list (intern (format "entry-%d" i)) i (/ i 10.0)
                  (format "entry %d" i) (vector i (1+ i)))
            alist))
    (with-temp-file (expand-file-name "data.el" read-speed-dir)
      (prin1 (list (nreverse paths) (nreverse alist)) (current-buffer)))
    (with-temp-file (expand-file-name "small.el" read-speed-dir)
      (dotimes (_ 10000) (insert "(foo bar 1)\n")))))

(defun read-speed-whole (stream text capture)
  (let ((pos 0) (count 0) forms)
    (condition-case nil
        (while t
          (let (object)
            (cond
             ((eq stream 'string)
              (let ((result (read-from-string text pos)))
                (setq object (car result) pos (cdr result))))
             (t (setq object (read stream))))
            (setq count (1+ count))
            (when capture
              (push (cons object
                          (cond ((bufferp stream) (1- (point)))
                                ((markerp stream) (1- (marker-position stream)))
                                (t pos)))
                    forms))))
      (end-of-file nil))
    (if capture
        (list (nreverse forms)
              (cond ((bufferp stream) (1- (point)))
                    ((markerp stream) (1- (marker-position stream)))
                    (t pos)))
      count)))

(defun read-speed-whole-row (file stream)
  (with-temp-buffer
    ;; .elc is identical raw data on both implementations.
    (if (string-suffix-p ".elc" file)
        (progn (set-buffer-multibyte nil)
               (insert-file-contents-literally (expand-file-name file read-speed-dir)))
      (insert-file-contents (expand-file-name file read-speed-dir)))
    (goto-char (point-min))
    (let* ((text (buffer-string))
           (source (cond ((eq stream 'buffer) (current-buffer))
                         ((eq stream 'marker) (copy-marker (point-min)))
                         (t stream)))
           (verify (equal read-speed-mode "verify")))
      (if verify
          (read-speed-whole source text t)
        ;; Warm the selected stream's entry point and buffer text cache.
        (if (eq source 'string)
            (read-from-string text)
          (read source)
          (goto-char (point-min))
          (when (markerp source) (set-marker source (point-min))))
        (let* ((start (float-time))
               (count (read-speed-whole source text nil)))
          (list (- (float-time) start) count))))))

(defun read-speed-run ()
  (let ((gc-cons-threshold most-positive-fixnum)
        (load-file-name nil)
        reference)
    (dolist (row (read-speed-micros))
      (let ((name (nth 0 row)) (text (nth 1 row)) (count (nth 2 row)))
        (when (or (null read-speed-row) (equal read-speed-row name))
          (if (equal read-speed-mode "verify")
              (push (cons name (read-from-string text)) reference)
            (read-from-string text)
            (let ((start (float-time)))
              (dotimes (_ count) (read-from-string text))
              (princ (format "%s %.3f us\n" name (/ (* 1e6 (- (float-time) start)) count))))))))
    (dolist (file '("small.el" "subr-x.elc" "subr-x.el" "data.el"))
      (dolist (stream '(buffer string marker))
        (let ((name (format "%s/%s" file stream)))
          (when (or (null read-speed-row) (equal read-speed-row name))
            (let ((result (read-speed-whole-row file stream)))
              (if (equal read-speed-mode "verify")
                  (push (cons name result) reference)
                (princ (format "%s %.6f s (%d forms)\n" name (car result) (cadr result)))))))))
    (when (equal read-speed-mode "verify")
      (let ((file (expand-file-name "read-speed.gnu" read-speed-dir)))
        (if (getenv "READ_SPEED_WRITE_REFERENCE")
            (let ((print-circle t) (print-escape-nonascii t) (print-escape-multibyte t)
                  (print-length nil) (print-level nil))
              (with-temp-file file
                (dolist (row (nreverse reference)) (prin1 row (current-buffer)) (terpri (current-buffer)))))
          (with-temp-buffer
            (insert-file-contents file)
            (dolist (row (nreverse reference))
              (unless (equal row (read (current-buffer)))
                (princ (format "Mismatch: %s\n" (car row)))
                (kill-emacs 1))))
          (princ "All reader rows match GNU Emacs\n"))))))

(when (and read-speed-row (equal read-speed-mode "verify"))
  (error "Unset READ_SPEED_ROW to verify the full table"))

(if (equal read-speed-mode "prepare") (read-speed-prepare) (read-speed-run))
(kill-emacs 0)

;;; read-speed.el ends here
