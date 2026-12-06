;;; par-load-machinery.el --- File loader bookkeeping and compiled reader -*- lexical-binding: t; -*-

(require 'seq)

(defvar par-load-machinery-hooks nil)
(defvar par-load-machinery-file-reference nil)

(defun par-load-machinery-write (file text)
  (let ((coding-system-for-write 'no-conversion))
    (write-region text nil file nil 'silent)))

(defun par-load-machinery-snapshot (files)
  (let (functions variables)
    (mapatoms
     (lambda (name)
       (when (string-prefix-p "par-lm-" (symbol-name name))
         (when (fboundp name)
           (push (list name (file-name-nondirectory (or (symbol-file name 'defun) ""))
                       (documentation name t))
                 functions))
         (when (boundp name)
           (push (list name (file-name-nondirectory (or (symbol-file name 'defvar) ""))
                       (symbol-value name))
                 variables)))))
    (prin1
     (list
      (sort functions (lambda (a b) (string< (car a) (car b))))
      (sort variables (lambda (a b) (string< (car a) (car b))))
      (mapcar (lambda (file) (cdr (assoc file load-history))) files)
      (delq nil (mapcar (lambda (name)
                         (and (string-prefix-p "par-lm-" (symbol-name name)) name))
                       features))
      (reverse par-load-machinery-hooks)))
    (terpri)))

(defvar par-load-machinery-chartab nil)
(defvar par-load-machinery-large-value nil)

(defun par-load-machinery-test-large-form (file)
  (par-load-machinery-write
   file
   (concat ";;; -*- lexical-binding: t; -*-\n"
           "(setq par-load-machinery-large-value \""
           (make-string 40000 ?x)
           "\")\n"))
  (load file nil t t)
  (prin1 (list 'large-form (length par-load-machinery-large-value)))
  (terpri))


;; Emacs 31.1 printed this table with `print-circle' enabled.
(defconst par-load-machinery-chartab-literal
  (concat
   "#^[default #^[nil nil par-load-machinery-table nil #^^[1 0 nil #^^[2 4096 "
   "nil nil #^^[3 4352 inherited nil nil nil nil nil nil nil nil nil nil nil nil "
   "nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil "
   "nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil "
   "nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil "
   "nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil "
   "nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil "
   "nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil "
   "nil] nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil "
   "nil nil nil nil nil nil nil nil nil nil nil] nil nil nil nil nil nil nil nil "
   "nil nil nil nil nil nil] nil nil nil nil nil nil nil nil nil nil nil nil nil "
   "nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil "
   "nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil "
   "nil nil nil nil nil nil nil nil nil nil nil nil nil nil] "
   "par-load-machinery-table #1=#^^[3 0 nil nil nil nil nil nil nil nil nil nil "
   "nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil "
   "nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil "
   "nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil "
   "nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil "
   "nil nil nil nil nil nil nil nil nil nil nil \"λ\" nil nil nil nil nil nil nil "
   "nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil "
   "nil nil nil nil] #^^[1 0 #^^[2 0 #1# nil nil nil nil nil nil nil nil nil nil "
   "nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil "
   "nil nil] #^^[2 4096 nil nil nil nil nil #^^[3 4736 \"漢字\" nil nil nil nil nil "
   "nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil "
   "nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil "
   "nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil "
   "nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil "
   "nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil "
   "nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil "
   "nil nil nil nil nil nil nil nil] nil nil nil nil nil nil nil nil nil nil nil "
   "nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil] nil nil nil nil "
   "nil nil nil nil nil nil nil nil nil nil] nil #^^[1 131072 nil #^^[2 135168 "
   "nil nil #^^[3 135424 \"遠\" nil nil nil nil nil nil nil nil nil nil nil nil nil "
   "nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil "
   "nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil "
   "nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil "
   "nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil "
   "nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil "
   "nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil] "
   "nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil "
   "nil nil nil nil nil nil nil nil nil nil] nil nil nil nil nil nil nil nil nil "
   "nil nil nil nil nil] nil nil nil nil nil nil nil nil nil nil nil nil nil nil "
   "nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil "
   "nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil nil "
   "nil nil nil nil nil nil nil nil nil metadata [1 2 3]]"))

(defun par-load-machinery-test-chartab (file)
  (put 'par-load-machinery-table 'char-table-extra-slots 2)
  (let* ((parent (make-char-table 'par-load-machinery-table))
         (table (make-char-table 'par-load-machinery-table))
         (coding-system-for-write 'utf-8-emacs))
    (set-char-table-range parent #x1100 'inherited)
    (set-char-table-range table ?a "λ")
    (set-char-table-range table #x1280 "漢字")
    (set-char-table-range table #x21100 "遠")
    (set-char-table-range table nil 'default)
    (set-char-table-parent table parent)
    (set-char-table-extra-slot table 0 'metadata)
    (set-char-table-extra-slot table 1 [1 2 3])
    (write-region
     (concat ";ELC\037\000\000\000\n;;; Compiled\n;;; in Emacs version 31.1\n"
             "(setq par-load-machinery-chartab '"
             par-load-machinery-chartab-literal
             ")\n")
     nil file nil 'silent)
    (load file nil t t)
    (let ((loaded par-load-machinery-chartab))
      (prin1
       (list 'char-table (char-table-p loaded) (equal loaded table)
             (char-table-subtype loaded)
             (char-table-range loaded nil)
             (equal (char-table-parent loaded) parent)
             (char-table-extra-slot loaded 0)
             (char-table-extra-slot loaded 1)
             (aref loaded ?a) (aref loaded #x1280) (aref loaded #x21100)))
      (terpri))
    (let ((literal (replace-regexp-in-string
                    "4352 inherited nil" "4352 nilish n\\il"
                    par-load-machinery-chartab-literal t t)))
      (write-region
       (concat ";ELC\037\000\000\000\n;;; Compiled\n;;; in Emacs version 31.1\n"
               "(setq par-load-machinery-chartab '" literal ")\n")
       nil file nil 'silent)
      (load file nil t t)
      (let ((parent (char-table-parent par-load-machinery-chartab)))
        (prin1 (list 'subtable-atom-boundaries
                     (aref parent #x1100) (aref parent #x1101)))
        (terpri)))
    (let ((previous par-load-machinery-chartab)
          (literal (replace-regexp-in-string
                    "4352 inherited nil" "4352 inherited nil nil"
                    par-load-machinery-chartab-literal t t)))
      (write-region
       (concat ";ELC\037\000\000\000\n;;; Compiled\n;;; in Emacs version 31.1\n"
               "(setq par-load-machinery-chartab '" literal ")\n")
       nil file nil 'silent)
      (prin1 (list 'invalid-subtable-size
                   (condition-case nil (progn (load file nil t t) nil)
                     (error t))
                   (eq previous par-load-machinery-chartab)))
      (terpri))
    (setq par-load-machinery-chartab table)
    (write-region
     ";ELC\037\000\000\000\n;;; Compiled\n;;; in Emacs version 31.1\n(setq par-load-machinery-chartab '#^[nil])\n"
     nil file nil 'silent)
    (prin1 (list 'invalid-char-table
                 (condition-case err (load file nil t t)
                   (error (car err)))
                 (equal table par-load-machinery-chartab)))
    (terpri)))

(let* ((dir (make-temp-file "par-load-machinery-" t))
       (compiled (expand-file-name "compiled.elc" dir))
       (inner (expand-file-name "inner.el" dir))
       (outer (expand-file-name "outer.el" dir))
       (failure (expand-file-name "failure.el" dir))
       (files (list compiled inner outer failure))
       (after-load-functions
        (list (lambda (file)
                (when (member file files)
                  (push (file-name-nondirectory file) par-load-machinery-hooks)))))
       (after-load-alist nil)
       (load-history (cons nil load-history)))
  (unwind-protect
      (progn
        (let* ((header ";ELC\037\000\000\000\n;;; Compiled\n;;; in Emacs version 31.1\n")
               (doc "External documentation.\037")
               (marker (format "#@%d " (1+ (length doc)))))
          (par-load-machinery-write
           compiled
           (concat header marker doc
                   (format "(defalias 'par-lm-compiled #[0 \"\\300\\207\" [42] 1 (#$ . %d)])\n"
                           (+ (length header) (length marker)))
                   "(defalias 'par-lm-inline #[0 \"\\300\\207\" [42] 1 \"Inline documentation.\"])\n"
                   "(defvar par-lm-propertized #(\"text\" 0 4 (face bold)))\n"
                   "(defvar par-lm-escapes (mapcar #'string-to-list '(\"\\0a\" \"\\12\" \"\\1418\" \"\\377\" \"\\400\" \"\\777\" \"\\x41\")))\n"
                   "(provide 'par-lm-compiled)\n"
                   "(provide 'par-lm-compiled)\n"
                   "#@00 (setq par-lm-unread t)\n")))
        (par-load-machinery-write
         inner "(defvar par-lm-dynamic lexical-binding)\n(defun par-lm-inner () \"Inner documentation.\" 1)\n")
        (par-load-machinery-write
         outer
         (format (concat ";;; -*- lexical-binding: t; -*-\n"
                         "(defvar par-lm-lexical lexical-binding)\n"
                         "(load %S nil t t)\n"
                         "(setq par-load-machinery-file-reference (file-name-nondirectory #$))\n"
                         "(defun par-lm-outer () \"Outer documentation.\" 2)\n"
                         "(provide 'par-lm-outer)\n")
                 inner))
        (par-load-machinery-write
         failure
         (concat ";;; -*- lexical-binding: t; -*-\n"
                 "(provide 'par-lm-before-error)\n"
                 "(defvar par-lm-before-error t)\n"
                 "(error \"Mid-file error\")\n"
                 "(defvar par-lm-after-error t)\n"))
        (eval-after-load compiled
          (lambda () (push 'compiled-file par-load-machinery-hooks)))
        (eval-after-load 'par-lm-outer
          (lambda () (push 'outer-feature par-load-machinery-hooks)))
        (load compiled nil t t)
        (par-load-machinery-snapshot files)
        ;; An older load-history entry may coexist with the newest one.
        (push (list compiled 'stale) (cdr load-history))
        (load compiled nil t t)
        (prin1 (list 'reload
                     (length (assoc compiled load-history))
                     (length (seq-filter (lambda (entry) (equal (car entry) compiled))
                                         load-history))
                     (and (memq nil load-history) t)))
        (terpri)
        (load outer nil t t)
        (prin1 (list 'source-file-reference par-load-machinery-file-reference))
        (terpri)
        (par-load-machinery-snapshot files)
        (condition-case err (load failure nil t t)
          (error (prin1 err) (terpri)))
        (par-load-machinery-snapshot files)
        (par-load-machinery-test-chartab (expand-file-name "chartab.elc" dir))
        (par-load-machinery-test-large-form (expand-file-name "large.el" dir)))
    (delete-directory dir t)))

;;; par-load-machinery.el ends here
