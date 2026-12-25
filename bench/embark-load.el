;;; embark-load.el --- Measure Embark and Consult load costs -*- lexical-binding: t; -*-

;; Generate and compile the offline fixture, then run in fresh processes:
;;   python3 bench/embark-like-generate.py build/embark-load
;;   emacs-31.1 -Q --batch -L build/embark-load -f batch-byte-compile build/embark-load/*.el
;;   EMBARK_LOAD_DIR=build/embark-load emacs-31.1 -Q --batch -l bench/embark-load.el
;;   EMBARK_LOAD_DIR=build/embark-load target/nelisp-dynamic --cold-load-from \
;;     build/nemacs-runtime.dump --eval '(nemacs-runtime-dump-reinit)' --load bench/embark-load.el
;; Set EMBARK_LOAD_REAL=1 for a directory containing the real libraries (or
;; containing their unpacked package directories). Optional integer variables
;; EMBARK_LOAD_SYMBOLS and EMBARK_LOAD_KEYS seed the obarray and global keymap.
;; EMBARK_LOAD_PARITY=1 emits a separate, sorted snapshot after the timing rows.
;; EMBARK_LOAD_NO_GC=1 raises the GC threshold for profiling.
;; On NeLisp, EMBARK_LOAD_PROFILE names the built-in profiler report.

(defun embark-load--setup (real)
  (let ((command (if real 'embark-act 'embark-fixture-command)))
    (global-set-key (kbd "C-.") command)
    (global-set-key (kbd "C-;") (if real 'embark-dwim command))
    (define-key minibuffer-local-map (kbd "C-.") command)
    (setq prefix-help-command (if real 'embark-prefix-help-command command))
    (add-hook 'embark-collect-mode-hook
              (if real 'consult-preview-at-point-mode 'embark-fixture-hook))))

(defun embark-load--bindings (map ancestors)
  (unless (memq map ancestors)
    (let ((ancestors (cons map ancestors)) bindings)
      (map-keymap
       (lambda (key binding)
         ;; Menu bindings can carry labels, help and cached key sequences.
         ;; Compare their commands and descend into menu prefix maps.
         (while (and (consp binding) (stringp (car binding)))
           (setq binding (cdr binding)))
         (when (eq (car-safe binding) 'menu-item)
           (setq binding (nth 2 binding)))
         (push (list (key-description (vector key))
                     (if (keymapp binding)
                         (embark-load--map binding ancestors)
                       binding))
               bindings))
       map)
      (sort bindings (lambda (left right) (string< (car left) (car right)))))))

(defun embark-load--map (map ancestors)
  (unless (memq map ancestors)
    (let ((parent (keymap-parent map)))
      (list :bindings (embark-load--bindings map ancestors)
            :parent (when parent
                      (embark-load--map parent (cons map ancestors)))))))

(defun embark-load--snapshot ()
  (let ((names '(global-map minibuffer-local-map))
        (print-circle t)
        (print-escape-newlines t)
        (print-escape-nonascii t)
        (print-escape-multibyte t)
        (print-length nil)
        (print-level nil))
    (mapatoms
     (lambda (name)
       (when (and (string-match-p "\\`\\(?:embark\\|consult\\)" (symbol-name name))
                  (boundp name)
                  (keymapp (symbol-value name)))
         (push name names))))
    (dolist (name (sort names (lambda (a b) (string< (symbol-name a) (symbol-name b)))))
      (prin1 (list name (embark-load--map (symbol-value name) nil)))
      (terpri))
    (prin1 (list prefix-help-command embark-collect-mode-hook))
    (terpri)))

(let* ((path (getenv "EMBARK_LOAD_DIR"))
       (real (getenv "EMBARK_LOAD_REAL"))
       (profile (getenv "EMBARK_LOAD_PROFILE"))
       (load-path (copy-sequence load-path))
       (gc-cons-threshold (if (or profile (getenv "EMBARK_LOAD_NO_GC"))
                              most-positive-fixnum
                            (and (boundp 'gc-cons-threshold) gc-cons-threshold)))
       (symbols (string-to-number (or (getenv "EMBARK_LOAD_SYMBOLS") "0")))
       (keys (string-to-number (or (getenv "EMBARK_LOAD_KEYS") "0")))
       (features-to-load '(compat ffap kmacro embark consult embark-consult))
       total)
  (unless (and path (file-directory-p path))
    (error "Set EMBARK_LOAD_DIR to the fixture directory"))
  (setq path (expand-file-name path))
  (dolist (entry (directory-files path t "\\`[^.]"))
    (when (file-directory-p entry)
      (push entry load-path)))
  (push path load-path)
  (dotimes (i symbols)
    (intern (format "embark-load-inert-%d" i)))
  (dotimes (i keys)
    (define-key global-map (vector (make-symbol (format "embark-load-event-%d" i))) 'ignore))
  (when profile
    (load (expand-file-name "lisp/nelisp-profiler.el" default-directory) nil t t)
    (nelisp-profiler-start))
  (setq total 0.0)
  (dolist (feature features-to-load)
    (when (featurep feature)
      (error "Feature %s is already loaded; use a fresh runtime" feature))
    (let ((start (float-time)))
      (require feature)
      (let ((elapsed (- (float-time) start)))
        (setq total (+ total elapsed))
        (princ (format "%s\t%.9f\n" feature elapsed)))))
  (let ((start (float-time)))
    (embark-load--setup real)
    (let ((elapsed (- (float-time) start)))
      (princ (format "setup\t%.9f\nwhole chain\t%.9f\n" elapsed (+ total elapsed)))))
  (when profile
    (nelisp-profiler-stop)
    (nelisp-profiler-report profile))
  (when (getenv "EMBARK_LOAD_PARITY")
    (embark-load--snapshot)))
