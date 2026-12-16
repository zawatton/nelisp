;;; emacs-load-preloaded.el --- Inert GNU bytecode image data -*- lexical-binding: t; -*-

;; Keep the image's GNU bytecode cohort without eagerly initializing optional
;; libraries.  Entries are consumed before evaluation.  Explicit loads and
;; edited runtime files retain the ordinary loader, including its JIT path.

(declare-function emacs-load--elc-skip-blocks "emacs-load" (source position limit))
(declare-function emacs-load--elc-read-fallback "emacs-load" (source start end native-end))
(declare-function emacs-load--read-file-string "emacs-load" (path &optional literal))
(declare-function emacs-load--elc-version "emacs-load" (source))
(declare-function emacs-load--periodic-gc "emacs-load" (count))
(declare-function nelisp--read-all-from-string-native "nelisp-standalone"
                  (source &optional start end encoding))
(declare-function nelisp--lh-record "nelisp-standalone" (file entries))

(defvar emacs-load-preloaded--files)
(defvar emacs-load--baked-docstrings)
(defvar load-file-name)
(defvar load-true-file-name)
(defvar inhibit-file-name-operation)
(defvar load-in-progress)
(defvar lexical-binding)
(defvar read-symbol-shorthands)
(defvar current-load-list)
(defvar nelisp--lh-file)
(defvar nelisp--lh-parked)
(defvar nelisp--lh-seg)

(defun emacs-load-preloaded--read (source resolved)
  "Read compiled SOURCE for RESOLVED without executing its forms."
  (let ((load-file-name resolved)
        (load-true-file-name resolved)
        (read-symbol-shorthands nil)
        (position 0) (limit (length source)) (next-hash -1) forms)
    (while (< (setq position (emacs-load--elc-skip-blocks source position limit)) limit)
      (let* ((native (and (fboundp 'nelisp--read-all-from-string-native)
                          (condition-case nil
                              (nelisp--read-all-from-string-native source position limit 1)
                            (error nil))))
             (parsed
              (progn
                (when (< next-hash position)
                  (setq next-hash (or (string-search "#^" source position) limit)))
                (if (and native (>= next-hash (cdr native)))
                    native
                  (emacs-load--elc-read-fallback source position limit (cdr native))))))
        (unless (and (consp parsed) (integerp (cdr parsed)) (> (cdr parsed) position))
          (signal 'end-of-file (list "compiled image reader made no progress" resolved)))
        (push (car parsed) forms)
        (setq position (cdr parsed))))
    (nreverse forms)))

(defun emacs-load-preloaded--visit-docs (object seen visitor)
  "Visit compiled documentation references in OBJECT once using SEEN."
  (unless (gethash object seen)
    (puthash object t seen)
    (cond
     ((closurep object)
      (when (> (length object) 4) (funcall visitor (aref object 4)))
      (when (byte-code-function-p object)
        (emacs-load-preloaded--visit-docs (aref object 2) seen visitor)))
     ((consp object)
      ;; Variable documentation and bytecode constants carry references too;
      ;; those names are not defined yet for the final symbol-property walk.
      (when (and (stringp (car object)) (integerp (cdr object)))
        (funcall visitor object))
      (emacs-load-preloaded--visit-docs (car object) seen visitor)
      (emacs-load-preloaded--visit-docs (cdr object) seen visitor))
     ((vectorp object)
      (dotimes (i (length object))
        (emacs-load-preloaded--visit-docs (aref object i) seen visitor))))))

(defun emacs-load-preloaded-prepare (runtime-file payload-file &optional doc-visitor)
  "Keep PAYLOAD-FILE's literals for RUNTIME-FILE's first implicit load.
The build selects PAYLOAD-FILE from its existing GNU bytecode cohort.
Only an exact digest match of RUNTIME-FILE may publish those literals.
Basename keys survive relocation; the digest rejects unrelated same-name files.
DOC-VISITOR can embed documentation while the build files are available."
  (let* ((runtime (emacs-load--read-file-string runtime-file t))
         (payload (emacs-load--read-file-string payload-file t)))
    (unless (and runtime payload (> (emacs-load--elc-version payload) 0))
      (error "Missing compiled image provider: %s / %s" runtime-file payload-file))
    (let ((forms (emacs-load-preloaded--read payload payload-file)))
      (when doc-visitor
        (unless emacs-load--baked-docstrings
          (setq emacs-load--baked-docstrings (make-hash-table :test 'eq)))
        (emacs-load-preloaded--visit-docs forms (make-hash-table :test 'eq) doc-visitor))
      (unless emacs-load-preloaded--files
        (setq emacs-load-preloaded--files (make-hash-table :test 'equal)))
      (puthash (file-name-nondirectory runtime-file)
               (vector (secure-hash 'sha256 runtime) forms)
               emacs-load-preloaded--files)
      (length forms))))

(defun emacs-load-preloaded-take (key source)
  "Consume KEY before evaluation and return its forms if SOURCE still matches."
  (let ((entry (gethash key emacs-load-preloaded--files)))
    (remhash key emacs-load-preloaded--files)
    (when (= (hash-table-count emacs-load-preloaded--files) 0)
      (setq emacs-load-preloaded--files nil))
    (and entry (equal (aref entry 0) (secure-hash 'sha256 source))
         (aref entry 1))))

(defun emacs-load-preloaded-evaluate (forms resolved)
  "Execute prepared FORMS with the compiled loader's bindings for RESOLVED."
  (let ((load-file-name resolved)
        (load-true-file-name resolved)
        (inhibit-file-name-operation nil)
        (load-in-progress t)
        (lexical-binding nil)
        (read-symbol-shorthands nil)
        (current-load-list (list resolved))
        (nelisp--lh-file resolved)
        (nelisp--lh-parked nil)
        (nelisp--lh-seg nil)
        (count 0))
    ;; Preserve the ordinary compiled stream's evaluation and GC boundaries.
    (dolist (form forms)
      (eval form nil)
      (emacs-load--periodic-gc (setq count (1+ count))))
    (when (fboundp 'nelisp--lh-record)
      (nelisp--lh-record resolved (cdr (nreverse current-load-list))))
    :compiled))

(defun emacs-load-preloaded-load (source resolved)
  "Load matching image data for SOURCE and RESOLVED, or return nil.
Keep GUI JIT requests on the ordinary compiled loader's recording path."
  (unless (and (not noninteractive) (bound-and-true-p after-init-time)
               (bound-and-true-p native-comp-jit-compilation))
    (let* ((key (file-name-nondirectory resolved))
           (forms (and (gethash key emacs-load-preloaded--files)
                       (emacs-load-preloaded-take key source))))
      (when forms (emacs-load-preloaded-evaluate forms resolved)))))

(provide 'emacs-load-preloaded)
;;; emacs-load-preloaded.el ends here
