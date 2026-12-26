;;; image-owner.el --- which definition of a function lives in the image -*- lexical-binding: t -*-

;; Usage, from the repository root (GNU Emacs, batch):
;;   emacs --batch -Q -l tools/ai/image-owner.el NAME [--binary FILE] [--dump FILE] [--root DIR]
;;
;; Prints, for the Lisp function NAME:
;;   - how the image runs it (builtin, native unit, byte code, interpreted
;;     source) and the chain of wrappers: aliases, advice and private originals
;;   - which source file defines the version in the image, and by what evidence
;;     (the image's load history, an equal body, or an equal first doc line)
;;   - every definition of NAME under lisp/, packages/, scripts/ and vendor/,
;;     with the conditions that guard it
;;   - its native row, if the image has one
;; Definitions a generator builds with backquote (`(defun ,name ...)) are not
;; found.

(require 'seq)
(require 'subr-x)

(defconst image-owner--dirs '("lisp" "packages" "scripts" "vendor"))
(defconst image-owner--guards
  '(if when unless cond and or with-eval-after-load eval-after-load eval-when-compile eval-and-compile))

(defun image-owner--guard (position next)
  "The condition under which the form at POSITION reaches the one at NEXT, or nil."
  (save-excursion
    (goto-char position)
    (let ((head (save-excursion (forward-char) (ignore-errors (read (current-buffer))))))
      (when (memq head image-owner--guards)
        (forward-char)
        (read (current-buffer))
        (pcase head
          ((or 'when 'unless 'with-eval-after-load 'eval-after-load)
           (format "%s %S" head (read (current-buffer))))
          ('if (let ((test (read (current-buffer))))
                 (forward-comment (point-max))
                 (cond ((> next (scan-sexps (point) 1)) (format "if not %S" test))
                       ((>= next (point)) (format "if %S" test)))))
          ('cond
           ;; The clause is the next enclosing list after the `cond' itself.
           (let (clause)
             (while (and (not clause) (< (point) next))
               (forward-comment (point-max))
               (if (> (scan-sexps (point) 1) next)
                   (setq clause (save-excursion (forward-char) (read (current-buffer))))
                 (forward-sexp)))
             (and clause (format "cond %S" clause))))
          ((or 'eval-when-compile 'eval-and-compile) (symbol-name head)))))))

(defun image-owner--scan-file (file name)
  "Definitions of NAME in FILE, as plists."
  (let ((regexp (concat "(\\(?:cl-\\)?\\(defun\\|defmacro\\|defsubst\\|defalias\\|defgeneric\\|"
                        "fset\\|define-inline\\)[ \t\n]+'?"
                        (regexp-quote (symbol-name name)) "[ \t\n()]"))
        (found nil))
    (with-temp-buffer
      (insert-file-contents file)
      (when (search-forward (symbol-name name) nil t)
        (goto-char (point-min))
        (with-syntax-table emacs-lisp-mode-syntax-table
          (while (re-search-forward regexp nil t)
            (let* ((start (match-beginning 0))
                   (kind (match-string 1))
                   (state (save-excursion (syntax-ppss start))))
              (unless (or (nth 3 state) (nth 4 state))
                (let ((opens (append (nth 9 state) (list start)))
                      (guards nil)
                      (form (save-excursion
                              (goto-char start)
                              (ignore-errors (read (current-buffer))))))
                  (while (cdr opens)
                    (let ((guard (ignore-errors (image-owner--guard (car opens) (cadr opens)))))
                      (when guard (push guard guards)))
                    (setq opens (cdr opens)))
                  (push (list :file file :line (line-number-at-pos start) :kind kind
                              :guards (nreverse guards) :form form)
                        found))))))))
    (nreverse found)))

(defun image-owner--definitions (root name)
  "All definitions of NAME under ROOT."
  (seq-mapcat
   (lambda (dir)
     (let ((directory (expand-file-name dir root)))
       (when (file-directory-p directory)
         (seq-mapcat (lambda (file) (image-owner--scan-file file name))
                     (seq-filter #'file-regular-p
                                 (directory-files-recursively directory "\\.el\\'"))))))
   image-owner--dirs))

(defun image-owner--builtin-arm (root name)
  "Where builtin NAME's dispatch arm is, else its entry in the builtin list."
  (let ((file (expand-file-name "scripts/nelisp-standalone-build.el" root))
        (quoted (format "%S" (symbol-name name))))
    (when (file-exists-p file)
      (with-temp-buffer
        (insert-file-contents file)
        (cond
         ((search-forward (format "((:lit %s)" quoted) nil t)
          (format "the builtin arm at scripts/nelisp-standalone-build.el:%d" (line-number-at-pos)))
         ((and (search-forward "(defconst nelisp-standalone--reader-builtins" nil t)
               (search-forward quoted nil t))
          (format "a native builtin, listed at scripts/nelisp-standalone-build.el:%d"
                  (line-number-at-pos))))))))

(defun image-owner--strip (body)
  (when (and (stringp (car body)) (cdr body))
    (setq body (cdr body)))
  (while (memq (car-safe (car body)) '(declare interactive))
    (setq body (cdr body)))
  body)

(defun image-owner--parts (form)
  "(ARGS DOC . BODY) of a definition FORM, or nil."
  (pcase form
    (`(,(or 'defun 'defmacro 'defsubst 'cl-defun 'cl-defsubst) ,_ ,args . ,body)
     (cons args (cons (and (stringp (car body)) (car body)) (image-owner--strip body))))
    (`(,(or 'defalias 'fset) ,_ (,(or 'function 'quote) (lambda ,args . ,body)) . ,_)
     (cons args (cons (and (stringp (car body)) (car body)) (image-owner--strip body))))))

(defun image-owner--source-path (root file)
  "FILE of the load history as a source file below ROOT."
  (let* ((path (replace-regexp-in-string "/build/nemacs-bootstrap\\.el\\.bytecode/" "/" file))
         (path (replace-regexp-in-string "\\.elc\\'" ".el" path)))
    (file-relative-name path root)))

(defun image-owner--evidence (root link definition)
  "(RANK . WHY) when DEFINITION can be the version LINK holds, else nil."
  (let* ((parts (image-owner--parts (plist-get definition :form)))
         (file (plist-get link :file))
         (source (plist-get link :source))
         (live (and source (ignore-errors (car (read-from-string source)))))
         (doc (plist-get link :doc))
         (same-doc (and doc parts (cadr parts)
                        (equal doc (car (split-string (substitute-command-keys (cadr parts)) "\n")))))
         (same-file (and file (equal (file-relative-name (plist-get definition :file) root)
                                     (image-owner--source-path root file)))))
    (cond
     ((and live parts (equal live (cons (car parts) (cddr parts))))
      (if same-file '(0 . "equal body, load history") '(1 . "equal body")))
     ((and same-file same-doc) '(2 . "load history, equal first doc line"))
     (same-file '(3 . "load history"))
     ((and (not file) same-doc) '(4 . "equal first doc line")))))

(defun image-owner--best (root link definitions)
  "The (WHY . DEFINITION) pairs with the strongest evidence."
  (let* ((found (delq nil (mapcar (lambda (d)
                                    (let ((why (image-owner--evidence root link d)))
                                      (and why (list (car why) (cdr why) d))))
                                  definitions)))
         (rank (and found (apply #'min (mapcar #'car found)))))
    (mapcar (lambda (f) (cons (nth 1 f) (nth 2 f)))
            (seq-filter (lambda (f) (= (car f) rank)) found))))

(defun image-owner--probe (root binary dump name)
  "Run the probe for NAME in the runtime; return its plists."
  (with-temp-buffer
    (let* ((home (make-temp-file "image-owner." t))
           (process-environment (append (list (concat "HOME=" home)
                                              (concat "NELISP_HOME=" root)
                                              (concat "IMAGE_OWNER_NAME=" (symbol-name name))
                                              "LC_ALL=C.UTF-8")
                                        process-environment))
           (status (unwind-protect
                       (call-process
                        binary nil t nil "--cold-load-from" dump "--eval"
                        (format "(progn (nemacs-runtime-dump-reinit) (load %S nil t t) (kill-emacs 0))"
                                (expand-file-name "tools/ai/image-owner-probe.el" root)))
                     (delete-directory home t))))
      (goto-char (point-min))
      (unless (and (eq status 0) (search-forward "\nIMAGE-OWNER-END\n" nil t))
        (error "The runtime probe failed (exit %s): %s" status
               (string-trim (buffer-substring (max (point-min) (- (point-max) 600)) (point-max)))))
      (goto-char (point-min))
      (let (records)
        (while (looking-at-p "(")
          (push (read (current-buffer)) records)
          (forward-line 1))
        (nreverse records)))))

(defconst image-owner--runs
  '((native-builtin . "builtin (native)")
    (native-fxir . "native unit (baked FXIR row)")
    (native-leaf . "native unit (leaf template)")
    (bytecode . "byte code")
    (word-vm . "byte code (word VM, compiled from source)")
    (interpreted . "interpreted source")
    (alias . "alias")))

(defun image-owner (root binary dump name)
  "Print the report for NAME."
  (let* ((records (image-owner--probe root binary dump name))
         (links (seq-filter (lambda (r) (plist-get r :name)) records))
         (row (seq-find (lambda (r) (plist-get r :row)) records))
         (first (car links)))
    (when (eq (plist-get first :runs) 'void)
      (princ (format "%s is not defined in the image.\n" name)))
    (dolist (link links)
      (let* ((this (plist-get link :name))
             (runs (plist-get link :runs))
             (definitions (unless (eq runs 'alias) (image-owner--definitions root this)))
             (arm (and (eq runs 'native-builtin) (image-owner--builtin-arm root this)))
             (best (image-owner--best root link definitions)))
        (princ (format "\n== %s (%s)\n" this (plist-get link :role)))
        (unless (eq runs 'void)
          (princ (format "runs as: %s%s%s%s\n"
                         (or (alist-get runs image-owner--runs) runs)
                         (if (plist-get link :macro) ", a macro" "")
                         (if (plist-get link :advised) ", advised" "")
                         (if (and (plist-get link :primitive) (not (eq runs 'native-builtin)))
                             ", presented as a primitive" "")))
          (cond
           ((eq runs 'alias))
           (arm (princ (format "in the image: %s\n" arm)))
           (best (dolist (owner best)
                   (princ (format "in the image: %s:%d (%s)\n"
                                  (file-relative-name (plist-get (cdr owner) :file) root)
                                  (plist-get (cdr owner) :line) (car owner)))))
           ((plist-get link :file)
            (princ (format "in the image: %s (load history; no definition form found there)\n"
                           (image-owner--source-path root (plist-get link :file)))))
           (t (princ (concat "in the image: unknown (no load history, no equal body or doc line;"
                             " is the dump older than the sources?)\n")))))
        (when definitions
          (princ "definitions in the sources:\n")
          (dolist (d definitions)
            (princ (format "  %s:%d %s%s%s\n"
                           (file-relative-name (plist-get d :file) root) (plist-get d :line)
                           (plist-get d :kind)
                           (if (plist-get d :guards)
                               (concat "  guard: " (string-join (plist-get d :guards) " / "))
                             "")
                           (if (seq-find (lambda (o) (eq (cdr o) d)) best) "  <== in the image" "")))))))
    (if row
        (let* ((id (plist-get row :row))
               (live (eql (plist-get first :selector) (- -16 id))))
          (princ (format "\nnative row: id %d, symbol nc_%d, lisp/nelisp-fxir-native-data.el; %s\n"
                         id id
                         (cond (live "the image runs it")
                               ((plist-get row :converted) "converted, but the current definition does not use it")
                               (t "NOT used: the current definition does not match it")))))
      (princ "\nnative row: none\n"))))

(defun image-owner-main ()
  (let* ((root (file-name-directory
                (directory-file-name
                 (file-name-directory
                  (directory-file-name (file-name-directory (or load-file-name buffer-file-name)))))))
         binary dump name)
    (while command-line-args-left
      (let ((arg (pop command-line-args-left)))
        (pcase arg
          ("--binary" (setq binary (pop command-line-args-left)))
          ("--dump" (setq dump (pop command-line-args-left)))
          ("--root" (setq root (pop command-line-args-left)))
          (_ (setq name (intern arg))))))
    (unless name
      (error "Usage: emacs --batch -Q -l tools/ai/image-owner.el NAME [--binary F] [--dump F] [--root D]"))
    (setq root (file-name-as-directory (expand-file-name root)))
    (setq binary (expand-file-name
                  (or binary (seq-find (lambda (f) (file-exists-p (expand-file-name f root)))
                                       '("target/nelisp-dynamic" "target/nelisp") "target/nelisp"))
                  root)
          dump (expand-file-name (or dump "build/nemacs-runtime.dump") root))
    (unless (and (file-executable-p binary) (file-exists-p dump))
      (error "Build the runtime first: %s and %s" binary dump))
    (image-owner root binary dump name)))

(when (and noninteractive load-file-name command-line-args-left)
  (condition-case err
      (image-owner-main)
    (error (message "image-owner: %s" (error-message-string err))
           (kill-emacs 1))))

(provide 'image-owner)
;;; image-owner.el ends here
