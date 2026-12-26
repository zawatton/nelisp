;;; emacs-cc-comp-2.el --- GNU comp.c primitives in Lisp -*- lexical-binding: t; -*-

;;; Code:

;; emacs-c-vars-gnu.el owns this C variable: the primitive objects available
;; to the front end.  The emitter uses its GNU ABI profile's own imports.
(defvar comp-subr-list)
(defvar comp-subr-arities-h (make-hash-table :test 'equal)
  "Primitive name to original arity, for the native compiler.")
(unless (condition-case nil (hash-table-p comp-subr-arities-h)
          (void-variable nil))
  (setq comp-subr-arities-h (make-hash-table :test 'equal)))

(defun emacs-cc-comp-2--snapshot-subr-arities ()
  "Fill `comp-subr-arities-h' from the primitives defined so far.
Like GNU loadup.el, record the arities rather than inspecting the current
function definition each time comp.el emits a call."
  ;; A plain start without the image has not loaded the owner of the variable.
  (unless (boundp 'comp-subr-list) (setq comp-subr-list nil))
  (mapatoms (lambda (name)
              (let ((function (symbol-function name)))
                (when (subr-primitive-p function)
                  (push function comp-subr-list)
                  (puthash name (subr-arity function) comp-subr-arities-h))))))

(defvar nelisp-eln-registration-isolated-namespace)
(defvar nelisp-eln-metadata-expected-abi-hash)
(defvar nelisp--eln-abi-hash)
(defvar load-true-file-name)
(defvar comp-loaded-comp-units-h (make-hash-table :test 'equal :weakness 'value)
  "Map native artifact paths to a live callable from each loaded unit.")
(defvar emacs-cc-comp-2--last-leaf nil
  "Last admitted native leaf used by suffix search, with its file identity.")

(defun emacs-cc-comp-2--leaf-stamp (filename)
  "Get FILENAME's identity and change times without depending on atime."
  (let ((attributes (file-attributes filename 'integer)))
    (when (and attributes (null (car attributes)))
      (nthcdr 5 attributes))))

(defun emacs-cc-comp-2--publish (filename registration)
  (let ((first (plist-get registration :callable))
        (second (plist-get registration :callable2)))
    (defalias (plist-get registration :name) first)
    (when second (defalias (plist-get registration :name2) second))
    (puthash filename first comp-loaded-comp-units-h)
    (or second first)))

(defun nelisp--load-eln-registration (filename)
  "Admit FILENAME and return its exports in an isolated namespace."
  (require 'emacs-parity-core-vars)
  (nelisp--initialize-eln-abi)
  (require 'nelisp-eln-registration)
  (let ((load-file-name filename)
        (nelisp-eln-metadata-expected-abi-hash nelisp--eln-abi-hash)
        (nelisp-eln-registration-isolated-namespace
         (nelisp-eln-registration-make-isolated-namespace)))
    (nelisp-eln-registration-load filename)))

(when (or (not (fboundp 'native-elisp-load))
          (autoloadp (symbol-function 'native-elisp-load)))
  (defun native-elisp-load (filename &optional late-load)
    "Load native elisp code FILENAME.
LATE-LOAD has to be non-nil when loading for deferred compilation."
    (unless (stringp filename)
      (signal 'wrong-type-argument (list 'stringp filename)))
    (let* ((swap (and (not late-load)
                      (equal (bound-and-true-p load-true-file-name) filename)))
           (stamp (and swap (emacs-cc-comp-2--leaf-stamp filename)))
           (previous emacs-cc-comp-2--last-leaf))
      (cond
       ((and stamp previous
             (equal filename (aref previous 0))
             (equal stamp (aref previous 1))
             (eq obarray (aref previous 2)))
        ;; This admitted unit's only top-level effect is a defun. Publish it
        ;; again through the same history-recording definer used by defalias.
        (let ((callable (aref previous 4)))
          (nl-afset (aref previous 3) callable)
          (puthash filename callable comp-loaded-comp-units-h)))
       ((string-empty-p filename)
        (signal 'native-lisp-file-inconsistent (list filename)))
       ((not (file-exists-p filename))
        (signal 'native-lisp-load-failed
                (list "file does not exists" filename)))
       ((file-directory-p filename)
        (signal 'native-lisp-load-failed
                (list filename (concat filename ": cannot read file data: Is a directory"))))
       ((with-temp-buffer
          (set-buffer-multibyte nil)
          (insert-file-contents-literally filename nil 0 4)
          (equal (buffer-string) (unibyte-string 127 ?E ?L ?F)))
        (require 'emacs-parity-core-vars)
        (unless (nelisp--native-loader-p)
          (signal 'native-lisp-load-failed
                  (list filename "Native Lisp loader unavailable")))
        (if late-load
            ;; Admit in a private namespace, then publish only definitions
            ;; still equal to their deferred bytecode candidates.
            (let* ((registration (nelisp--load-eln-registration filename))
                   (name (plist-get registration :name))
                   (second (plist-get registration :name2)))
              (require 'emacs-cc-comp-1)
              (comp--late-register-subr name nil nil nil nil nil registration)
              (when second
                (comp--late-register-subr second nil nil nil nil nil registration))
              registration)
          (nelisp--initialize-eln-abi)
          (require 'nelisp-eln-registration)
          ;; Admit the complete unit before changing any existing definition.
          (let* ((load-file-name (if swap load-file-name filename))
                 (nelisp-eln-metadata-expected-abi-hash nelisp--eln-abi-hash)
                 (nelisp-eln-registration-isolated-namespace
                  (nelisp-eln-registration-make-isolated-namespace))
                 (registration (nelisp-eln-registration-load filename t)))
            (if (plist-get registration :callable)
                (let ((function (emacs-cc-comp-2--publish filename registration)))
                  (when (and stamp (null (plist-get registration :callable2))
                             (equal (subr-arity function) '(0 . 0))
                             (equal stamp (emacs-cc-comp-2--leaf-stamp filename)))
                    (setq emacs-cc-comp-2--last-leaf
                          (vector filename stamp obarray
                                  (plist-get registration :name) function)))
                  function)
              ;; A completed LIMPLE top-level run can return nil. The suffix
              ;; loader needs a success value to record the native load.
              (or (plist-get registration :value) swap)))))
       (t
        (signal 'native-lisp-load-failed
                (list filename (concat filename ": file too short"))))))))

(provide 'emacs-cc-comp-2)

;;; emacs-cc-comp-2.el ends here
