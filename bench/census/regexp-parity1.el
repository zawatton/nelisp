;;; regexp-parity1.el --- Regexp parity workload driver  -*- lexical-binding: t; -*-

(defvar regexp-parity-buffer)
(defvar regexp-parity-text)
(defvar regexp-parity-result)
(defvar regexp-parity-fresh-inputs)

(defun regexp-parity-prepare-fresh-inputs ()
  "Construct the same regexp corpus before either timed count starts."
  (let ((large-extension-set
         (regexp-opt
          '("adoc" "asm" "awk" "bash" "bib" "c" "cc" "cfg" "clj" "cmake"
            "conf" "cpp" "cr" "cs" "css" "csv" "dart" "diff" "dockerfile" "edn"
            "el" "elm" "erl" "ex" "fish" "go" "graphql" "h" "hpp" "hs"
            "html" "ini" "java" "jl" "js" "json" "jsx" "kt" "less" "lisp"
            "lua" "m" "md" "mk" "ml" "org" "patch" "php" "pl" "proto"
            "py" "r" "rb" "rs" "rst" "scala" "scss" "sh" "sql" "svg"
            "swift" "tex" "toml" "ts" "tsx" "txt" "vim" "xml" "yaml" "zig")))
        (extensions (regexp-opt '("el" "elm" "erl" "ex" "fish" "go" "h" "hpp" "hs" "lua")))
        (inputs (make-vector 361 nil)))
    (dotimes (i (length inputs))
      (let ((key (format "file%04d" i)))
        (aset inputs i
              (pcase (% i 3)
                (0 (cons (concat "\\." (if (= i 360) large-extension-set extensions)
                                 "-" key "\\'")
                         (concat ".el-" key)))
                (1 (cons (concat "\\`/" key "/\\(?:[Mm]akefile\\|"
                                 "[Cc]onfig[._-][[:alnum:]_]+\\|"
                                 "notes\\.\\(?:md\\|org\\)\\)\\'")
                         (concat "/" key "/Config_test")))
                (_ (cons (concat "\\`/\\(?:sftp\\|ssh\\|doas\\):[^:/]+@" key
                                 ":[^:]+\\'")
                         (concat "/ssh:user@" key ":/tmp/test.el")))))))
    (setq regexp-parity-fresh-inputs inputs)))

(defconst regexp-parity-workloads
  '(("P1" 3 30 298
     (with-temp-buffer
       (insert regexp-parity-text)
       (goto-char 1)
       (let ((count 0))
         (while (re-search-forward "\\(def\\)un" nil t)
           (replace-match "\\1UN")
           (setq count (1+ count)))
         count)))
    ("P2" 200 2000 nil (string-match-p "[\200-\377]" "(defun foo (x)"))
    ("P3" 200 2000 1 (string-match (format "a%db" i) (format "xa%db" i)))
    ("P4" 2000 20000 0 (let ((case-fold-search t)) (string-match "[a-z]+" "Hello World")))
    ("P5" 2000 20000 0 (string-match-p "\\`[[:alnum:]]" "abc"))
    ("P6" 2000 20000 3 (string-match "foo" "xx foo yy"))
    ("P7" 2000 20000 nil (with-current-buffer regexp-parity-buffer (goto-char 500) (looking-at "(defun")))
    ("P8" 200 2000 nil (with-current-buffer regexp-parity-buffer (goto-char 1) (re-search-forward "zqxj" nil t)))
    ("P9" 20 200 282
     (with-current-buffer regexp-parity-buffer
       (goto-char 1)
       (let ((count 0))
         (while (re-search-forward "^(defun \\([^ ]+\\)" nil t)
           (setq count (1+ count)))
         count)))
    ("rsr" 3 30 298
     (with-temp-buffer
       (insert regexp-parity-text)
       (goto-char 1)
       (let ((count 0))
         (while (search-forward "defun" nil t)
           (replace-match "DEFUN" t t)
           (setq count (1+ count)))
         count)))
    ("rcjs" 2000 20000 3 (string-match-p "\\cj+" "abc日本語テキストdef"))
    ("smd" 2000 20000 nil (set-match-data (list 1 3 1 2 2 3)))
    ("gmd" 2000 20000 (1 3 1 2 2 3)
     (progn (string-match "\\(a\\)\\(b\\)" "xab") (match-data)))
    ("rfc" 36 360 0
     (let* ((input (aref regexp-parity-fresh-inputs (1+ i)))
            (start (string-match (car input) (cdr input))))
       (unless (eq start 0)
         (error "Fresh regexp %d did not match: %S" i input))
       start))))

(defun regexp-parity-prepare (row)
  (when (equal row "rfc")
    (regexp-parity-prepare-fresh-inputs))
  (when (member row '("P1" "P7" "P8" "P9" "rsr"))
    (setq regexp-parity-buffer (get-buffer-create "pm"))
    (with-current-buffer regexp-parity-buffer
      (erase-buffer)
      (insert-file-contents "vendor/emacs-lisp/subr.el")
      (when (equal row "rsr") (emacs-lisp-mode))
      (setq regexp-parity-text (buffer-string))))
  (let* ((workload (assoc row regexp-parity-workloads))
         (step (byte-compile `(lambda (i) (ignore i) ,(nth 4 workload))))
         (expected (nth 3 workload)))
    (unless (byte-code-function-p step)
      (error "%s step was not byte-compiled" row))
    (setq regexp-parity-result (funcall step -1))
    (unless (equal regexp-parity-result expected)
      (error "%s expected %S, got %S" row expected regexp-parity-result))
    step))

(defun regexp-parity-main (&optional row n)
  (let* ((row (or row (getenv "REGEXP_ROW")))
         (n (or n (string-to-number (getenv "REGEXP_N"))))
         (timed (getenv "REGEXP_TIME"))
         (gc-cons-threshold most-positive-fixnum)
         (step (regexp-parity-prepare row))
         (loop (byte-compile '(lambda (step n)
                                (dotimes (i n)
                                  (setq regexp-parity-result (funcall step i))))))
         (expected (nth 3 (assoc row regexp-parity-workloads)))
         (start (when timed (current-time))))
    (funcall loop step n)
    (when timed
      (princ (format "REGEXP-ELAPSED %.9f\n" (float-time (time-subtract (current-time) start)))))
    (unless (equal regexp-parity-result expected)
      (error "%s expected %S, got %S" row expected regexp-parity-result))
    (when (equal row "smd")
      (unless (equal (match-data t) '(1 3 1 2 2 3))
        (error "smd did not install the expected match data")))
    (princ "REGEXP-COMPLETE\n")))
