;;; wordlist.el --- Count words, a filter for the application test -*- lexical-binding: t; -*-

;; Usage: wordlist [--top N] [--all] [FILE...]
;; One source file and one data file.  Reads the files, or standard input.

(defun wordlist-stop-words ()
  "Return the table of the words that are not counted."
  (let ((table (make-hash-table :test 'equal)))
    (with-temp-buffer
      (insert-file-contents (nelisp-application-file "data/stop-words.txt"))
      (dolist (word (split-string (buffer-string) "\n" t)) (puthash word t table)))
    table))

(defun wordlist-count (stop)
  "Return an alist of the words of the current buffer that are not in STOP."
  (let ((table (make-hash-table :test 'equal)) result)
    (goto-char (point-min))
    (while (re-search-forward "[[:alpha:]]+" nil t)
      (let ((word (downcase (match-string 0))))
        (unless (gethash word stop) (puthash word (1+ (gethash word table 0)) table))))
    (maphash (lambda (word count) (push (cons word count) result)) table)
    (sort result (lambda (a b) (or (> (cdr a) (cdr b))
                                   (and (= (cdr a) (cdr b)) (string< (car a) (car b))))))))

(defun wordlist-read-standard-input ()
  "Insert all lines of standard input."
  (let (line)
    (while (setq line (ignore-errors (read-from-minibuffer ""))) (insert line "\n"))))

(defun wordlist-main ()
  "Run the program: 0 for success, 1 for an unreadable file, 2 for wrong usage."
  (let ((top 3) (all nil) (files nil) (status 0) (arguments command-line-args-left))
    (setq command-line-args-left nil)
    (catch 'usage
      (while arguments
        (let ((argument (pop arguments)))
          (cond ((equal argument "--all") (setq all t))
                ((equal argument "--top")
                 (setq top (string-to-number (or (pop arguments) "")))
                 (when (< top 1) (throw 'usage (setq status 2))))
                ((equal argument "--") (setq files (append (reverse arguments) files)
                                             arguments nil))
                ((string-prefix-p "--" argument) (throw 'usage (setq status 2)))
                (t (push argument files))))))
    (if (= status 2) (message "usage: wordlist [--top N] [--all] [FILE...]")
      (with-temp-buffer
        (dolist (file (nreverse files))
          (condition-case err
              (progn (goto-char (point-max)) (insert-file-contents file) (goto-char (point-max))
                     (insert "\n"))
            (file-error (message "wordlist: %s: %s" file (nth 2 err)) (setq status 1))))
        (when (and (= (buffer-size) 0) (= status 0)) (wordlist-read-standard-input))
        (dolist (entry (take top (wordlist-count (if all (make-hash-table) (wordlist-stop-words)))))
          (princ (format "%4d %s\n" (cdr entry) (car entry))))))
    status))
