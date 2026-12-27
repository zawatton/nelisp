;;; seq.el --- Load the GNU sequence library  -*- lexical-binding: t; -*-

(defvar nelisp-bootstrap-bytecode-directory)

(let* ((source (expand-file-name
                "emacs-lisp/emacs-lisp/seq.el"
                (or (and (boundp 'nelisp-emacs-vendor-root) nelisp-emacs-vendor-root)
                    (expand-file-name "../../../vendor"
                                      (file-name-directory load-file-name)))))
       (generated (and (boundp 'nelisp-bootstrap-bytecode-directory)
                       nelisp-bootstrap-bytecode-directory
                       (expand-file-name "vendor/emacs-lisp/emacs-lisp/seq.elc"
                                         nelisp-bootstrap-bytecode-directory)))
       (compiled (if (and generated (file-readable-p generated))
                     generated
                   (concat source "c")))
       saved)
  ;; These entry points have rows in nelisp-fxir-native-data.el. Keep the
  ;; registered functions when the GNU file installs its generic dispatchers.
  (when (fboundp 'nelisp--write-stdout-bytes)
    (dolist (name '(seq-elt seq-length seq-map seq-reduce seq-uniq))
      (when (fboundp name)
        (push (cons name (symbol-function name)) saved))))
  (unwind-protect
      (cond
       ((not (file-readable-p compiled)) (load source nil 'no-message t t))
       ((fboundp 'nelisp--load-vendor-bytecode) (nelisp--load-vendor-bytecode compiled))
       (t (load compiled nil 'no-message t t)))
    (dolist (entry saved)
      (fset (car entry) (cdr entry)))))

;; GNU Emacs 31 added this generic to its source seq.el.  The cached
;; vendor byte-code may predate it, so preserve the default method here.
(unless (fboundp 'seq-into-sequence)
  (cl-defgeneric seq-into-sequence (sequence)
    "Convert SEQUENCE into a sequence.

The default implementation is to signal an error if SEQUENCE is not a
sequence, specific functions should be implemented for new types
of sequence.

This does not modify SEQUENCE."
    (unless (sequencep sequence)
      (error "Cannot convert %S into a sequence" sequence))
    sequence))

;;; seq.el ends here
