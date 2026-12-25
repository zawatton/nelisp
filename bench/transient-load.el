;;; transient-load.el --- Cold Transient load benchmark  -*- lexical-binding: t; -*-

;; Load this driver with -l and invoke transient-load-run with -f.
;; Run in separate fresh batch processes with TRANSIENT_LOAD_MODE=require
;; (default) and TRANSIENT_LOAD_MODE=split.  Put the intended .elc first on
;; load-path.  TRANSIENT_LOAD_PARITY=1 adds untimed semantic snapshots.
;; TRANSIENT_LOAD_MODE=profile runs only the require, with automatic GC off.
;; Set TRANSIENT_LOAD_PROFILE to a snapshot path to use NeLisp's profiler.
;; TRANSIENT_LOAD_MODE=startup requires Org, Evil, Transient and Magit Section
;; in that order. Add the package directories to load-path before running it.
;; Split mode reports zero-based form indices. TRANSIENT_LOAD_ALL_FORMS=1
;; also emits every form by index so rows can be matched across runtimes.

(defvar transient--prefix)
(defvar transient--layout)
(defvar transient--suffixes)
(defvar transient--refreshp)
(defvar transient--predicate-map)
(defvar transient--transient-map)
(defvar transient--redisplay-map)

(defun transient-load--row (tag value)
  (prin1 (list tag value))
  (terpri))

(defun transient-load--elapsed (start)
  (float-time (time-subtract (current-time) start)))

(defun transient-load--symbols ()
  (if (fboundp 'nelisp--intern-table-symbols)
      (nelisp--intern-table-symbols)
    (let (symbols)
      (mapatoms (lambda (symbol) (push symbol symbols)))
      symbols)))

(defun transient-load--sort (objects)
  (sort objects (lambda (a b) (string< (prin1-to-string a)
                                      (prin1-to-string b)))))

(defun transient-load--definitions ()
  (let (functions variables)
    (dolist (symbol (transient-load--symbols))
      (let ((name (symbol-name symbol)))
        (when (or (string-prefix-p "transient-" name)
                  (string-prefix-p "transient:" name)
                  (eq symbol 'transient))
          (when (fboundp symbol)
            (push symbol functions))
          (when (boundp symbol)
            (push symbol variables)))))
    (list functions variables)))

(defun transient-load--map-entries (root map prefix entries)
  (map-keymap
   (lambda (event binding)
     (let ((key (vconcat prefix (vector event))))
       (if (keymapp binding)
           (transient-load--map-entries root binding key entries)
         ;; A parent and a child may both enumerate the same prefix.
         ;; Compare the effective leaf binding under the whole key sequence.
         (let ((effective (lookup-key root key)))
           (when (and effective (not (integerp effective)))
             (puthash (key-description key) effective entries))))))
   map))

(defun transient-load--map (map)
  (let ((entries (make-hash-table :test 'equal)) bindings)
    (transient-load--map-entries map map [] entries)
    (maphash (lambda (key binding) (push (list key binding) bindings)) entries)
    (transient-load--sort bindings)))

(defun transient-load--new-symbols (after before)
  (let (new)
    (dolist (symbol after)
      (unless (memq symbol before)
        (push symbol new)))
    (transient-load--sort new)))

(defun transient-load--slots (slots)
  (mapcar (lambda (slot)
            (list (cl--slot-descriptor-name slot)
                  (cl--slot-descriptor-type slot)))
          slots))

(defun transient-load--snapshot (before)
  (let ((after (transient-load--definitions)))
    (transient-load--row
     'definitions
     (list (transient-load--new-symbols (car after) (car before))
           (transient-load--new-symbols (cadr after) (cadr before)))))
  (dolist (class '(transient-prefix transient-suffix))
    (let (methods)
      (dolist (symbol (transient-load--symbols))
        (let ((generic (get symbol 'cl--generic)))
          (when generic
            (dolist (method (cl--generic-method-table generic))
              (let ((specializers (cl--generic-method-specializers method)))
                (when (memq class specializers)
                  (push (list symbol (cl--generic-method-qualifiers method) specializers)
                        methods)))))))
      (let ((object (eieio--class-object class)))
        (transient-load--row
         class
         (list (transient-load--slots (eieio--class-slots object))
               (transient-load--slots (eieio--class-class-slots object))
               (transient-load--sort (copy-sequence
                                      (eieio--class-initarg-tuples object)))
               (transient-load--sort methods))))))
  (dolist (name '(transient-map transient-base-map transient-edit-map))
    (transient-load--row name (transient-load--map (symbol-value name)))))

(defun transient-load--suffix ()
  (interactive))

(defun transient-load--synthetic ()
  (let ((index 0) entries)
    (dolist (key (string-to-list "abcdefghijklmnopqrstuvwxyz1234"))
      (push (list (char-to-string key)
                  (format "Entry %d" index)
                  (if (< index 15)
                      'transient-load--suffix
                    (format "--option-%d" index)))
            entries)
      (setq index (1+ index)))
    (let ((form (list 'transient-define-prefix 'transient-load--menu nil
                      (vconcat (list "Synthetic") (nreverse entries))))
          (start (current-time)))
      (eval form t)
      (transient-load--row 'define-seconds (transient-load--elapsed start))))
  ;; Run the object and keymap initialization shared with transient-setup.
  ;; This also avoids history, window selection and command-loop side effects.
  (let (transient--prefix transient--layout transient--suffixes
        transient--refreshp transient--predicate-map transient--transient-map
        transient--redisplay-map)
    (let ((start (current-time)))
      (transient--init-transient 'transient-load--menu)
      (transient-load--row 'setup-seconds (transient-load--elapsed start)))
    (let* ((entries (transient--flatten-suffixes (car transient--layout)))
           (infixes 0))
      (dolist (entry entries)
        (when (cl-typep entry 'transient-infix)
          (setq infixes (1+ infixes))))
      (unless (and (= (length entries) 30) (= infixes 15))
        (error "Expected 15 suffixes and 15 infixes in the synthetic group")))
    (when (getenv "TRANSIENT_LOAD_PARITY")
      (transient-load--row
       'synthetic-bindings (transient-load--map transient--transient-map)))))

(defun transient-load--read (file)
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert-file-contents-literally file)
    (goto-char (point-min))
    (let ((start (current-time)) forms)
      (condition-case nil
          (while t (push (read (current-buffer)) forms))
        (end-of-file nil))
      (transient-load--row 'read-seconds (transient-load--elapsed start))
      (nreverse forms))))

(defun transient-load--split (file)
  (let* ((load-file-name file)
         (load-in-progress t)
         (forms (transient-load--read file))
         (index 0) costs)
    (transient-load--row 'form-count (length forms))
    (let ((start (current-time)))
      (dolist (form forms)
        (let ((form-start (current-time)))
          (eval form t)
          (push (list index
                      (cond ((consp form) (car form))
                            ((byte-code-function-p form) 'byte-code)
                            (t (type-of form)))
                      (transient-load--elapsed form-start))
                costs))
        (setq index (1+ index)))
      (transient-load--row 'eval-seconds (transient-load--elapsed start)))
    (unless (featurep 'transient)
      (error "Evaluating %s did not provide transient" file))
    (let ((count 0))
      (dolist (row (sort costs (lambda (a b) (> (nth 2 a) (nth 2 b)))))
        (when (< count 20)
          (transient-load--row 'top-form row)
          (setq count (1+ count))))
      (when (getenv "TRANSIENT_LOAD_ALL_FORMS")
        (dolist (row (sort costs (lambda (a b) (< (car a) (car b)))))
          (transient-load--row 'form row))))))

(defun transient-load--profile ()
  (let ((gc-cons-threshold most-positive-fixnum)
        (gc-cons-percentage 1.0)
        (snapshot (getenv "TRANSIENT_LOAD_PROFILE")))
    (if snapshot
        (progn
          (unless (and (fboundp 'nelisp--profiler-control)
                       (nelisp--profiler-control 0))
            (error "Could not start NeLisp profiling"))
          (unwind-protect (require 'transient)
            (nelisp--profiler-control 1))
          (unless (nelisp--profiler-control 2 snapshot)
            (error "Could not write profile to %s" snapshot)))
      (require 'transient))))

(defun transient-load--startup ()
  (let ((start (current-time)) rows)
    (dolist (feature '(org evil transient magit-section))
      (let* ((file (locate-library (symbol-name feature)))
             (already-loaded (featurep feature))
             (require-start (current-time)))
        (if (and (eq feature 'magit-section) (not file) (not already-loaded))
            (push (list feature 'unavailable) rows)
          (require feature)
          (push (list feature (transient-load--elapsed require-start)
                      file already-loaded)
                rows))))
    (transient-load--row 'startup-seconds (transient-load--elapsed start))
    (dolist (row (nreverse rows))
      (transient-load--row 'startup-require row))))

(defun transient-load-run ()
  "Measure Transient loading in the current fresh batch process."
  (let ((mode (or (getenv "TRANSIENT_LOAD_MODE") "require"))
        (file (locate-library "transient"))
        (before features))
    (when (featurep 'transient)
      (error "Transient is already loaded"))
    (unless (and file (string-suffix-p ".elc" file))
      (error "Expected Transient .elc on load-path, got %S" file))
    (cond
     ((equal mode "split")
      (transient-load--row 'elc file)
      (transient-load--split file))
     ((equal mode "profile")
      (transient-load--profile))
     ((equal mode "startup")
      (transient-load--startup))
     ((equal mode "require")
      (let* ((parity (getenv "TRANSIENT_LOAD_PARITY"))
             (definitions (and parity (transient-load--definitions)))
             (start (current-time)))
        (require 'transient)
        (transient-load--row 'require-seconds (transient-load--elapsed start))
        (transient-load--row 'elc file)
        (transient-load--row 'features-before (transient-load--sort (copy-sequence before)))
        (transient-load--row
         'features-added
         (transient-load--sort
          (delq nil (mapcar (lambda (item) (unless (memq item before) item))
                            features))))
        (when parity (transient-load--snapshot definitions))
        (transient-load--synthetic)
        (when parity (transient-load--snapshot definitions))))
     (t (error "Unknown TRANSIENT_LOAD_MODE %S" mode)))))

;;; transient-load.el ends here
