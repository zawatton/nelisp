;;; vendor-closure.el --- GNU load closure of a library, against vendor/ -*- lexical-binding: t; -*-

;; emacs -Q --batch -l tools/ai/vendor-closure.el -f vendor-closure-batch \
;;       [--missing] [--all] LIBRARY...
;;
;; Reads the SOURCE of each library (the runtime loads source, so
;; compile-time requires count) and follows, transitively:
;;   require   a `require' outside any function body
;;   compile   a `require' or `load' inside `eval-when-compile'
;;   load      a `load' or `load-library' outside any function body
;; It also lists, without following them unless --all is given:
;;   autoload  an `autoload' form
;;   lazy      a `require' or `load' inside a function body
;; One line per library: STATE KIND LIBRARY PARENT, where STATE is
;; `have' (in vendor/), `MISSING', `preloaded' (dumped into GNU) or
;; `nosource'.  --missing prints only the MISSING lines.

;;; Code:

(require 'cl-lib)

(defvar vendor-closure-source-path load-path
  "Directories searched for library sources.")

(defvar vendor-closure-vendor-dir
  (expand-file-name "../../vendor/emacs-lisp/"
                    (file-name-directory (or load-file-name buffer-file-name
                                             default-directory)))
  "Root of the vendored copy of GNU's lisp/ tree.")

(defvar vendor-closure-preloaded
  (and (boundp 'preloaded-file-list)
       (mapcar (lambda (f) (replace-regexp-in-string "\\.elc?\\'" "" f))
               preloaded-file-list))
  "Libraries already in the GNU image.")

(defconst vendor-closure--follow '(require compile load)
  "Edge kinds that load another file while the library itself loads.")

(defun vendor-closure--file (library)
  "Return the source file of LIBRARY, or nil."
  (locate-file (replace-regexp-in-string "\\.elc?\\'" "" library)
               vendor-closure-source-path '(".el" ".el.gz")))

(defun vendor-closure--relative (file)
  "Return FILE as a library name relative to the root of its lisp tree."
  (let ((name (replace-regexp-in-string "\\.el\\(\\.gz\\)?\\'" "" file))
        (best nil))
    ;; The shortest search directory containing FILE is the tree root.
    (dolist (dir vendor-closure-source-path)
      (let ((dir (file-name-as-directory (expand-file-name (or dir ".")))))
        (when (and (string-prefix-p dir name)
                   (or (null best) (< (length dir) (length best))))
          (setq best dir))))
    (if best (substring name (length best)) (file-name-nondirectory name))))

(defun vendor-closure--quoted-name (form)
  "Return the symbol of FORM when it is a quoted symbol."
  (and (eq (car-safe form) 'quote) (symbolp (cadr form)) (cadr form)))

(defun vendor-closure--walk (form compile body emit)
  "Call EMIT with KIND and library name for each load request in FORM.
COMPILE is non-nil inside `eval-when-compile', BODY inside a function."
  (when (and (consp form) (not (memq (car form) '(quote \` declare-function))))
    (let ((head (car form))
          (kind (cond (body 'lazy) (compile 'compile))))
      (pcase head
        ('require
         (let ((feature (vendor-closure--quoted-name (nth 1 form))))
           (when feature
             (funcall emit (or kind 'require)
                      (if (stringp (nth 2 form))
                          (nth 2 form)
                        (symbol-name feature))))))
        ((or 'load 'load-library)
         (when (stringp (nth 1 form))
           (funcall emit (or kind 'load) (nth 1 form))))
        ('autoload
          (when (stringp (nth 2 form))
            (funcall emit 'autoload (nth 2 form)))))
      (when (eq head 'eval-when-compile) (setq compile t))
      (when (memq head '(defun defsubst defmacro cl-defun cl-defmacro
                          cl-defmethod define-minor-mode define-derived-mode
                          lambda))
        (setq body t))
      (while (consp form)
        (vendor-closure--walk (car form) compile body emit)
        (setq form (cdr form))))))

(defun vendor-closure-edges (file)
  "Return the (KIND . LIBRARY) requests in source FILE, in order."
  (let (edges (inhibit-message t))
    (with-temp-buffer
      (insert-file-contents file)
      (goto-char (point-min))
      (condition-case nil
          (while t
            (vendor-closure--walk
             (read (current-buffer)) nil nil
             (lambda (kind library) (push (cons kind library) edges))))
        (end-of-file nil)))
    (delete-dups (nreverse edges))))

(defun vendor-closure--state (name file)
  "Return the state of library NAME whose source is FILE."
  (cond ((null file) 'nosource)
        ((member name vendor-closure-preloaded) 'preloaded)
        ((file-exists-p (expand-file-name (concat name ".el")
                                          vendor-closure-vendor-dir))
         'have)
        (t 'MISSING)))

(defun vendor-closure (libraries &optional all)
  "Return the load closure of LIBRARIES as (STATE KIND NAME PARENT) rows.
With ALL, follow `autoload' and lazy requests too.  A library reached
both ways is reported with the load-time kind and followed."
  (let ((seen (make-hash-table :test #'equal))
        (queue (mapcar (lambda (l) (list 'require l "-")) libraries))
        later rows)
    ;; Load-time requests first, so that a lazy mention never wins.
    (while (or queue later)
      (unless queue
        (setq queue (nreverse later) later nil))
      (pcase-let* ((`(,kind ,library ,parent) (pop queue))
                   (file (vendor-closure--file library))
                   (name (if file (vendor-closure--relative file) library)))
        (unless (gethash name seen)
          (puthash name t seen)
          (let ((state (vendor-closure--state name file)))
            (push (list state kind name parent) rows)
            (when (and file (not (eq state 'preloaded))
                       (or all (memq kind vendor-closure--follow)))
              (let (now)
                (dolist (edge (vendor-closure-edges file))
                  (let ((item (list (car edge) (cdr edge) name)))
                    (if (memq (car edge) vendor-closure--follow)
                        (push item now)
                      (push item later))))
                (setq queue (append queue (nreverse now)))))))))
    (nreverse rows)))

(defun vendor-closure-batch ()
  "Print the closure of the libraries named on the command line."
  (let (missing-only all libraries)
    (dolist (arg command-line-args-left)
      (pcase arg
        ("--missing" (setq missing-only t))
        ("--all" (setq all t))
        ("--" nil)
        (_ (push arg libraries))))
    (setq command-line-args-left nil)
    (let ((rows (vendor-closure (nreverse libraries) all)))
      (dolist (row rows)
        (when (or (not missing-only) (eq (car row) 'MISSING))
          (princ (apply #'format "%-9s %-8s %s\t%s\n" row))))
      (princ (format "vendor-closure: %d libraries, %d missing\n"
                     (length rows)
                     (cl-count 'MISSING rows :key #'car))))))

(provide 'vendor-closure)
;;; vendor-closure.el ends here
