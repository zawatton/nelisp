;;; nemacs-runtime-image-preload.el --- NeLisp runtime-image preload forms  -*- lexical-binding: t; -*-

;;; Commentary:

;; Shared preload entry points for `make bake-*-runtime-image'.  Keep the
;; Makefile recipes as small as possible so new runtime-image lanes can be
;; added without duplicating the load-path/bootstrap form.

;;; Code:

;; The preload entry point binds this before the late-loaded GNU Custom
;; declarations can affect the standalone evaluator's lexical decisions.
;; Byte-compiling during the bake before the GNU libraries are loaded
;; autoloads bytecomp, which drags cl-generic in early and breaks its
;; later preload (void-variable method-cache).  Compile at once when
;; bytecomp is already loaded; otherwise queue the names, and the image
;; preload compiles them once bytecomp loads.
(defvar nemacs-runtime--deferred-byte-compile nil
  "Function names whose byte-compilation waits for bytecomp.")
(unless (fboundp 'nemacs-runtime-defer-byte-compile)
  (defun nemacs-runtime-defer-byte-compile (symbols)
    "Byte-compile SYMBOLS now if bytecomp is loaded, else queue them."
    (if (featurep 'bytecomp)
        (dolist (symbol symbols)
          (byte-compile symbol))
      (setq nemacs-runtime--deferred-byte-compile
            (append nemacs-runtime--deferred-byte-compile symbols)))))

(internal--define-uninitialized-variable 'custom-delayed-init-variables)

;; Source-v1 runtime image replay preserves top-level `setq' more reliably
;; than `defconst', while functions below need these variables after boot.
(setq nemacs-runtime-image-preload--script-directory
      (file-name-directory
       (or (and (boundp 'load-file-name) load-file-name)
           (and (boundp 'buffer-file-name) buffer-file-name)
           "")))

(setq nemacs-runtime-image-package-load-paths
      '("packages/emacs-lib-core/src"
        "packages/emacs-lib-facade/src"
        "packages/emacs-lib-text-core/src"))

(defun nemacs-runtime-image--deduplicate-load-path (paths)
  "Return PATHS in order, with only the first occurrence of each entry."
  (let ((seen (make-hash-table :test 'equal))
        (unique nil))
    (dolist (path paths)
      (unless (gethash path seen)
        (puthash path t seen)
        (push path unique)))
    (nreverse unique)))

(defun nemacs-runtime-image--ascii-case-table ()
  "Make `ascii-case-table' map ASCII letters only.
GNU's mule.el copies the standard case table before characters.el adds
the other scripts' case pairs; here they are there already."
  (when (boundp 'ascii-case-table)
    (let ((down (make-char-table 'case-table))
          (up (make-char-table 'case-table))
          (i 0))
      (while (< i 128)
        (aset down i (if (and (>= i ?A) (<= i ?Z)) (+ i 32) i))
        (aset up i (if (and (>= i ?a) (<= i ?z)) (- i 32) i))
        (setq i (1+ i)))
      (set-char-table-extra-slot down 0 up)
      (setq ascii-case-table down))))

(defun nemacs-runtime-image--record-library-paths (repo-root)
  "Record libraries replayed from the bytecode cache under their source paths.
GNU's `load-history' names the library on `load-path'; `require-with-check'
and `symbol-file' compare against that name, not a build cache."
  (dolist (history (list load-history
                         (and (boundp 'nelisp--lh-parked) nelisp--lh-parked)))
    (dolist (entry (copy-sequence history))
      (let ((file (car entry)))
        (when (and (stringp file)
                   (string-match "\\.el\\.bytecode/" file))
          (let* ((relative (substring file (match-end 0)))
                 (installed (concat repo-root "/" relative)))
            (unless (file-exists-p installed)
              (setq installed (locate-library
                               (file-name-sans-extension
                                (file-name-nondirectory relative)))))
            (when installed
              ;; One entry for each file: `assoc' finds only the first.
              (let ((twin (assoc installed history)))
                (if (null twin)
                    (setcar entry installed)
                  (setcdr twin (append (cdr twin) (cdr entry)))
                  (setcar entry nil)
                  (setcdr entry nil)))))))))
  ;; The emptied entries leave the lists.
  (setq load-history (delete '(nil) load-history))
  (when (boundp 'nelisp--lh-parked)
    (setq nelisp--lh-parked (delete '(nil) nelisp--lh-parked))))

(defvar lisp-directory)
(defvar nemacs-runtime-image-preload--relative-root nil)
(defvar nemacs-runtime-image-preload--relative-loaded-files nil)

(defun nemacs-runtime-image-preload--relative-elc (original source resolved &rest arguments)
  "Create image documentation references relative to the bake root.
The file has already been read; its active filename and after-load event
must use the same spelling, including for deferred Custom initializers."
  (let ((file (if (and nemacs-runtime-image-preload--relative-root
                       (string-prefix-p nemacs-runtime-image-preload--relative-root resolved))
                  (file-relative-name resolved nemacs-runtime-image-preload--relative-root)
                resolved)))
    (when (and nemacs-runtime-image-preload--relative-loaded-files
               (not (equal file resolved)))
      (puthash resolved file nemacs-runtime-image-preload--relative-loaded-files))
    (apply original source file arguments)))

(defun nemacs-runtime-image-preload--relative-after-load (original file &rest arguments)
  "Keep FILE consistent with the active filename of a baked ELC load."
  (apply original
         (or (and nemacs-runtime-image-preload--relative-loaded-files
                  (gethash file nemacs-runtime-image-preload--relative-loaded-files))
             file)
         arguments))

(defun nemacs-runtime-image-preload--doc-base (reference)
  "Return the bake directory for an image-local relative DOC REFERENCE."
  (when (and nemacs-runtime-image-preload--relative-root
             (consp reference) (stringp (car reference))
             (string-match-p "\\`\\(?:vendor\\|build\\|packages\\|lisp\\|src\\|scripts\\)/" (car reference)))
    nemacs-runtime-image-preload--relative-root))

(defun nemacs-runtime-image-preload--relative-doc (original reference &rest arguments)
  "Read an image-local relative reference without changing its identity."
  (let ((lisp-directory (or (nemacs-runtime-image-preload--doc-base reference)
                            (and (boundp 'lisp-directory) lisp-directory))))
    (apply original reference arguments)))

(defun nemacs-runtime-image-preload--finish-relative-docs ()
  "Restore the ordinary loader and documentation providers before saving."
  (advice-remove 'emacs-load--eval-elc #'nemacs-runtime-image-preload--relative-elc)
  (advice-remove 'get-doc-string #'nemacs-runtime-image-preload--relative-doc)
  (advice-remove 'do-after-load-evaluation #'nemacs-runtime-image-preload--relative-after-load)
  (setq nemacs-runtime-image-preload--relative-root nil
        nemacs-runtime-image-preload--relative-loaded-files nil))

(defun nemacs-runtime-image-preload--home-settings ()
  "Write file names below the HOME of the bake with \"~/\" again.
Only user options: `project-list-file', `calc-settings-file' and others are
computed when their library is loaded, here during the bake."
  (let* ((home (file-name-as-directory (or (getenv "HOME") "~")))
         (names (list home (file-name-as-directory (expand-file-name home)))))
    (mapatoms
     (lambda (symbol)
       (when (and (get symbol 'standard-value) (boundp symbol))
         (let ((value (default-value symbol)))
           (when (stringp value)
             (dolist (name names)
               (when (string-prefix-p name value)
                 (set-default symbol
                              (concat "~/" (substring value (length name)))))))))))))

(defun nemacs-runtime-image-setup-paths (repo-root)
  "Install REPO-ROOT's package/app scaffold and vendor paths for a bake."
  (setq nemacs-runtime-image-preload--relative-root
        (file-name-as-directory (expand-file-name repo-root))
        nemacs-runtime-image-preload--relative-loaded-files (make-hash-table :test 'equal))
  (advice-add 'emacs-load--eval-elc :around #'nemacs-runtime-image-preload--relative-elc)
  (advice-add 'get-doc-string :around #'nemacs-runtime-image-preload--relative-doc)
  (advice-add 'do-after-load-evaluation :around #'nemacs-runtime-image-preload--relative-after-load)
  ;; The Win64 PE is compiled for Windows, but the bootstrap's early OS probe
  ;; can publish Linux before this preloader runs.  Preserve the compiled
  ;; configuration as the explicit identity so path operations below and the
  ;; later bundle use Windows drive semantics.
  (let ((compiled-configuration
         (and (boundp 'system-configuration) system-configuration)))
    (when (or (eq (and (boundp 'system-type) system-type) 'windows-nt)
              (and (stringp compiled-configuration)
                   (string-match-p
                    "\\`x86_64-.*-windows-\\(msvc\\|gnu\\)\\'"
                    compiled-configuration)))
      (setq emacs-os-explicit-system-type 'windows-nt
            emacs-os-explicit-system-configuration compiled-configuration
            system-type 'windows-nt
            default-directory (file-name-as-directory repo-root))))
  (unless (boundp 'load-path)
    (defvar load-path nil))
  (setq nelisp-emacs-vendor-root (concat repo-root "/vendor"))
  ;; The staging target installs the Lisp and omits the GNU C source tree.
  ;; Keep an absolute, absent source path so repo probes do not run git at /.
  (when (file-directory-p (concat repo-root "/share/emacs/31.1/lisp"))
    (setq source-directory (concat repo-root "/share/emacs/31.1/source/")))
  (setq load-path
        (append (mapcar (lambda (path) (concat repo-root "/" path))
                        nemacs-runtime-image-package-load-paths)
                ;; Package paths stay first.  This exposes src-only facades
                ;; such as `emacs-imenu' and `emacs-xref' to runtime-image
                ;; lazy wrappers until they are promoted into packages.
                (list (concat repo-root "/src"))
                (list (concat repo-root "/vendor/emacs-lisp")
                      (concat repo-root "/vendor/emacs-lisp/emacs-lisp")
                      (concat repo-root "/vendor/emacs-lisp/vc")
                      (concat repo-root "/vendor/emacs-lisp/international")
                      (concat repo-root "/vendor/emacs-lisp/obsolete")
                      ;; Doc 37 (task #16): vendor Tramp's own
                      ;; directory plus `parse-time''s home under
                      ;; calendar/.  Path-only -- nothing here `require's
                      ;; Tramp into the baked image (Doc 37 risk #10);
                      ;; `nemacs-tramp-setup' calls `require' dynamically
                      ;; after session start.
                      (concat repo-root "/vendor/emacs-lisp/net")
                      (concat repo-root "/vendor/emacs-lisp/calendar")
                      (concat repo-root "/lisp"))
                load-path))
  t)

(defun nemacs-runtime-image--core-source-file (repo-root name)
  "Return REPO-ROOT/src/NAME."
  (concat repo-root "/src/" name))

(defun nemacs-runtime-image-preload--load-source-file (file)
  "Load FILE robustly on both host Emacs and standalone runtime images."
  (if (and (string-suffix-p ".elc" file)
           (fboundp 'nelisp--load-vendor-bytecode))
      (nelisp--load-vendor-bytecode file)
    (load file nil 'no-message t t)))

(defun nemacs-runtime-image-preload--embed-file-doc (value)
  "Embed the bytes of a readable compiled Lisp documentation reference."
  (when (and (consp value)
             (stringp (car value)) (integerp (cdr value))
             (not (gethash value emacs-load--baked-docstrings))
             (file-readable-p
              (expand-file-name (car value)
                                (or (nemacs-runtime-image-preload--doc-base value)
                                    (and (boundp 'lisp-directory) lisp-directory)))))
    (let ((doc (get-doc-string value t)))
      (when (stringp doc)
        (puthash value doc emacs-load--baked-docstrings)))))

(defun nemacs-runtime-image-materialize-documentation ()
  "Embed documentation files' referenced strings before serializing the image.
Preserve the original reference objects and callable identities."
  (unless emacs-load--baked-docstrings
    (setq emacs-load--baked-docstrings (make-hash-table :test 'eq)))
  (mapatoms
   (lambda (name)
     (let* ((cell (symbol-function name))
            (fn (if (eq (car-safe cell) 'macro) (cdr cell) cell))
            (doc (cond ((and (closurep fn) (> (length fn) 4)) (aref fn 4))
                       ((or (autoloadp fn) (eq (car-safe fn) 'lambda)) (nth 2 fn)))))
       ;; Early bundle loads can read #$ before load-file-name is available.
       ;; Recover the filename from provenance before freezing the reference;
       ;; otherwise commandp mistakes (nil . OFFSET) for an OClosure slot on
       ;; every lookup. Keep the reference identity used by the doc cache.
       (when (and (consp doc) (null (car doc)) (integerp (cdr doc)))
         (let ((file (symbol-file name 'defun)))
           (when (and (stringp file) (string-suffix-p ".elc" file))
             (setcar doc file))))
       (nemacs-runtime-image-preload--embed-file-doc doc))
     (dolist (property '(function-documentation variable-documentation
                         group-documentation face-documentation))
       (nemacs-runtime-image-preload--embed-file-doc (get name property))))))

(defvar nemacs-runtime-image-preload--bytecode-libraries
  '("emacs-lisp/register.el" "staged-emacs-lisp/window.el"
    "emacs-lisp/emacs-lisp/cconv.el" "emacs-lisp/progmodes/cc-fonts.el"
    "emacs-lisp/emacs-lisp/cl-macs.el" "emacs-lisp/term.el"
    "emacs-lisp/eshell/esh-util.el"
    ;; `which' names these commands' class, byte code as in GNU.
    "emacs-lisp/eshell/em-basic.el")
  "GNU libraries compiled for the post-bootstrap preload.
Their exact compiled file is resolved by `nemacs-runtime-image-preload--gnu-file'.")

(defvar nelisp-bootstrap-bytecode-directory nil
  "Generated bytecode directory belonging to the loaded bootstrap bundle.")

(defvar nelisp-bootstrap-late-bytecode-libraries nil
  "GNU libraries with generated bytecode for the post-bootstrap preload.")

(defun nemacs-runtime-image-preload--gnu-file (repo-root library)
  "Resolve LIBRARY in REPO-ROOT: its GNU source, or its GNU byte code for
the staged files and `nemacs-runtime-image-preload--bytecode-libraries'."
  (let* ((source (concat repo-root "/vendor/" library))
         (compiled
          (cond
           ((member library '("staged-emacs-lisp/window.el"))
            (concat repo-root "/vendor/emacs-lisp/"
                    (file-name-nondirectory library) "c"))
           ;; Run hot GNU libraries from source: NeLisp executes GNU byte
           ;; code several times slower than its own closures (key-parse
           ;; 863 us as byte code vs 280 us from source, GNU 5.5 us), and
           ;; init.el calls these thousands of times (keymap-set,
           ;; key-parse, key-valid-p, define-keymap).  Same GNU source,
           ;; same behaviour; measured 2026-11-29 (owner init replay,
           ;; two bakes): 15.7 -> 14.9 s harness, 16.7 -> 15.8-15.9 s
           ;; with the journal directory present.
           ((not (member library
                         nemacs-runtime-image-preload--bytecode-libraries))
            nil)
           ((string-suffix-p ".el" library) (concat source "c"))))
         (generated
          (and nelisp-bootstrap-bytecode-directory
               (or compiled (member library nelisp-bootstrap-late-bytecode-libraries))
               (expand-file-name
                (concat "vendor/" library "c")
                nelisp-bootstrap-bytecode-directory))))
    (cond ((and generated (file-readable-p generated)) generated)
          ((and compiled (file-readable-p compiled)) compiled)
          (t source))))

(defun nemacs-runtime-image--ensure-core-after-bootstrap (repo-root)
  "Make the batch entry visible after a bootstrap load.

The runtime-image replay path does not currently preserve every side-effect
that the standalone bootstrap bundle relies on, especially feature-registry
updates from fallback forms.  If the bundle load returns with `nemacs-main'
still missing, load the source entry files directly and fail loudly if the
batch entry is still unavailable."
  (unless (featurep 'nemacs-main)
    (load (nemacs-runtime-image--core-source-file repo-root "emacs-fns.el")
          nil 'no-message t t)
    (load (nemacs-runtime-image--core-source-file repo-root "nemacs-main.el")
          nil 'no-message t t))
  (unless (featurep 'nemacs-main)
    (error "runtime bootstrap did not provide nemacs-main"))
  (unless (fboundp 'nemacs-batch-main)
    (error "runtime bootstrap did not define nemacs-batch-main"))
  t)

(defun nemacs-runtime-image-load-bootstrap (repo-root bootstrap-file)
  "Load BOOTSTRAP-FILE for REPO-ROOT when it is non-empty."
  ;; The bootstrap loader macro-expands the complete bundle before evaluating
  ;; its forms.  This C-level hook is declared later in that bundle, but is
  ;; referenced by an earlier editing helper during eager expansion.
  (defvar first-change-hook nil)
  (when (and bootstrap-file
             (not (string= bootstrap-file "")))
    (load bootstrap-file nil 'no-message t t))
  (nemacs-runtime-image--ensure-core-after-bootstrap repo-root)
  t)

(defconst nemacs-runtime-image-preload--compiled-prerequisites
  '(("emacs-lisp/emacs-lisp/cl-generic.el" byte-opt)
    ("emacs-lisp/mouse.el" rect)
    ("emacs-lisp/tab-bar.el" icons))
  "Features the previous source preload brought in while expanding these files.")

(defun nemacs-runtime-image-preload--load-gnu-libraries (repo-root)
  "Load GNU 31.1 libraries after the NeLisp image substrate is ready.
The list follows loadup.el order.  Obarray and abbrev are already in the
bootstrap, ahead of the bundled mode definitions that create abbrev tables."
  (dolist (library '("emacs-lisp/emacs-lisp/debug-early.el"
                     "emacs-lisp/version.el"
                     "emacs-lisp/env.el"
                     "emacs-lisp/format.el"
                     "staged-emacs-lisp/window.el"
                     "staged-emacs-lisp/faces.el"
                     ;; The class registry precedes the dispatcher.
                     ;; Publish advice after the dispatcher and bundled seq.
                     "emacs-lisp/emacs-lisp/cl-preloaded.el"
                     "emacs-lisp/emacs-lisp/cl-generic.el"
                     "emacs-lisp/emacs-lisp/nadvice.el"
                     "emacs-lisp/frame.el"
                     "emacs-lisp/term/tty-colors.el"
                     "emacs-lisp/send-to.el"
                     "emacs-lisp/mouse.el"
                     "emacs-lisp/scroll-bar.el"
                     "emacs-lisp/select.el"
                     "emacs-lisp/emacs-lisp/easymenu.el"
                     "emacs-lisp/rfn-eshadow.el"
                     "emacs-lisp/frameset.el"
                     "emacs-lisp/tab-bar.el"
                     "emacs-lisp/textmodes/page.el"
                     "emacs-lisp/register.el"
                     ;; The GNU mode calls header-line-indent-mode, normally
                     ;; an autoload from display-line-numbers.el.
                     "emacs-lisp/display-line-numbers.el"
                     "emacs-lisp/emacs-lisp/tabulated-list.el"
                     "emacs-lisp/buff-menu.el"
                     "emacs-lisp/fringe.el"
                     "emacs-lisp/image.el"
                     "emacs-lisp/international/fontset.el"
                     "emacs-lisp/dynamic-setting.el"
                     "emacs-lisp/touch-screen.el"
                     "emacs-lisp/term/common-win.el"
                     "emacs-lisp/disp-table.el"
                     "emacs-lisp/mwheel.el"
                     "emacs-lisp/emacs-lisp/float-sup.el"
                     "emacs-lisp/paren.el"
                     "emacs-lisp/emacs-lisp/shorthands.el"
                     "emacs-lisp/emacs-lisp/eldoc.el"
                     "emacs-lisp/tooltip.el"
                     "emacs-lisp/emacs-lisp/rmc.el"
                     "emacs-lisp/international/mule-util.el"
                     "emacs-lisp/hex-util.el"
                     ;; GNU loaddefs autoloads these functions.  The source
                     ;; deliberately has no `provide' form.
                     "emacs-lisp/emacs-lisp/map-ynp.el"
                     "emacs-lisp/international/idna-mapping.el"
                     "emacs-lisp/international/emoji-labels.el"
                     ;; The bootstrap has already loaded GNU button.el.
                     "emacs-lisp/help-mode.el"
                     ;; cl-extra's help integration needs help-mode.  Load
                     ;; both CL autoload providers before consumers run.
                     "emacs-lisp/emacs-lisp/cl-seq.el"
                     "emacs-lisp/emacs-lisp/cl-extra.el"
                     "emacs-lisp/international/iso-transl.el"
                     "emacs-lisp/case-table.el"
                     "emacs-lisp/emacs-lisp/easy-mmode.el"
                     "emacs-lisp/help.el"
                     "emacs-lisp/hl-line.el"
                     "emacs-lisp/skeleton.el"
                     "emacs-lisp/so-long.el"
                     "emacs-lisp/keymap.el"
                     "emacs-lisp/wid-edit.el"
                     "emacs-lisp/cus-face.el"
                     "emacs-lisp/term.el"
                     "emacs-lisp/epa-hook.el"
                     "emacs-lisp/bindings.el"
                     "emacs-lisp/files.el"
                     "emacs-lisp/menu-bar.el"
                     ;; VC consults every handled backend on the first
                     ;; visit and save; loading them there cost 0.4 s per
                     ;; session.  GNU loads them lazily from fast bytecode.
                     "emacs-lisp/vc/diff-mode.el"
                     "emacs-lisp/vc/vc-rcs.el"
                     "emacs-lisp/vc/vc-cvs.el"
                     "emacs-lisp/vc/vc-svn.el"
                     "emacs-lisp/vc/vc-sccs.el"
                     "emacs-lisp/vc/vc-src.el"
                     "emacs-lisp/vc/vc-bzr.el"
                     "emacs-lisp/vc/vc-git.el"
                     "emacs-lisp/vc/vc-hg.el"
                     "emacs-lisp/international/ja-dic-utl.el"
                     ;; The generated esh-util bytecode skips its compile-time
                     ;; FTP require; source fallback preserves GNU behavior.
                     "emacs-lisp/eshell/esh-util.el"
                     "emacs-lisp/eshell/eshell.el"
                     "emacs-lisp/eshell/em-basic.el"
                     "emacs-lisp/progmodes/cc-engine.el"
                     "emacs-lisp/progmodes/cc-fonts.el"
                     "emacs-lisp/emacs-lisp/cconv.el"
                     ;; Org can reach treesit through built-in major modes.
                     ;; Bake the GNU Lisp library once; parser availability
                     ;; remains a decision of the optional primitive backend.
                     "emacs-lisp/treesit.el"
                     "emacs-lisp/calc/calc.el"))
    (when (and (equal library "emacs-lisp/menu-bar.el")
               (not (featurep 'menu-bar)))
      ;; Earlier bootstrap consumers use provisional maps.  GNU initializes
      ;; the complete menus with defvar, which requires unbound variables.
      (makunbound 'menu-bar-edit-menu)
      (makunbound 'menu-bar-options-menu))
    (when (and (equal library "emacs-lisp/bindings.el")
               (boundp 'emacs-redisplay--mode-line-placeholders))
      ;; Redisplay's standalone placeholders are terminal-shaped constants.
      ;; GNU's mode-line constructs are `defvar's, so unbind the placeholders
      ;; that are still in place and let bindings.el install the real ones.
      (dolist (symbol emacs-redisplay--mode-line-placeholders)
        (makunbound symbol))
      (setq emacs-redisplay--mode-line-placeholders nil))
    ;; Keep the byte-compiled GNU file accessors.  Interpreting them
    ;; changes the error datum when an attribute list has an improper tail.
    ;; env.el supplies the public environment API over getenv-internal.
    (let ((pins (when (equal library "emacs-lisp/files.el")
                  (append
                   ;; Keep the generated Dired implementation when the
                   ;; bootstrap has installed its guarded decode helpers.
                   (and (fboundp 'emacs-dired-listing--decode-plan)
                        '(insert-directory insert-directory-clean))
                   '(file-attribute-type file-attribute-link-number
                     file-attribute-user-id file-attribute-group-id
                     file-attribute-access-time file-attribute-modification-time
                     file-attribute-status-change-time file-attribute-size
                     file-attribute-modes file-attribute-inode-number
                     file-attribute-device-number file-attribute-identifier))))
          saved)
      (dolist (name pins)
        (when (fboundp name)
          (push (cons name (symbol-function name)) saved)))
      (unwind-protect
          (condition-case err
              (let ((file (nemacs-runtime-image-preload--gnu-file
                           repo-root library)))
                (when (string-suffix-p ".elc" file)
                  (dolist (feature (cdr (assoc library
                                              nemacs-runtime-image-preload--compiled-prerequisites)))
                    (require feature)))
                (let ((earlier-minor-modes
                       (and (equal library "emacs-lisp/bindings.el")
                            (boundp 'minor-mode-alist)
                            (copy-sequence minor-mode-alist))))
                  (nemacs-runtime-image-preload--load-source-file file)
                  ;; bindings.el `setq's minor-mode-alist; GNU loads it
                  ;; before the minor modes registered here (eldoc), so
                  ;; keep their lighters.
                  (dolist (entry (reverse earlier-minor-modes))
                    (unless (assq (car-safe entry) minor-mode-alist)
                      (push entry minor-mode-alist)))))
            (error
             (message "Error preloading GNU library %s" library)
             (signal (car err) (cdr err))))
        (dolist (entry saved)
          (fset (car entry) (cdr entry))))))
  ;; GNU's Snarf-documentation indexes etc/DOC at dump time.  Build the
  ;; primitive docstring table here so the first `documentation' call
  ;; (C-h f, eldoc) does not scan the 1 MB file (3 s in a session).
  (when (fboundp 'emacs-cc-doc-1--subr-docs)
    (emacs-cc-doc-1--subr-docs))
  ;; Snarf-documentation also records C variables' DOC offsets.
  (when (fboundp 'emacs-cc-doc-1-install-variable-offsets)
    (emacs-cc-doc-1-install-variable-offsets)))

(defun tab-bar-current-tab (&optional frame)
  "Return the selected tab's parameters on FRAME."
  (cdr (tab-bar--current-tab-find nil frame)))

(defun tab-bar-current-tab-index (&optional frame)
  "Return the zero-based index of the selected tab on FRAME."
  (tab-bar--current-tab-index nil frame))

(defun nemacs-runtime-image-preload-batch (repo-root bootstrap-file)
  "Preload the batch nemacs entry into the current NeLisp image."
  (nemacs-runtime-image-setup-paths repo-root)
  (nemacs-runtime-image-load-bootstrap repo-root bootstrap-file)
  (nemacs-runtime-image-finish-batch-preload repo-root))

(defun nemacs-runtime-image-finish-batch-preload (repo-root)
  "Install the batch libraries and bridges after the bootstrap has loaded."
  ;; The early bundle slot is before Custom. GNU cl-lib.elc calls
  ;; custom-declare-variable directly, so defer it until Custom is live.
  (let ((provider (nemacs-runtime-image-preload--gnu-file
                   repo-root "emacs-lisp/emacs-lisp/cl-lib.el"))
        (owner (symbol-file 'cl-pushnew 'defun)))
    (unless (equal owner provider)
      (nemacs-runtime-image-preload--load-source-file provider)))
  ;; regexp-opt is otherwise autoloaded from its .elc; its functions run
  ;; on every `regexp-opt' call during startup, faster from source.
  (load (concat repo-root "/vendor/emacs-lisp/emacs-lisp/regexp-opt.el")
        nil 'no-message t t)
  ;; GNU's dumped loaddefs.el also makes the Edit > Bookmarks keymap a
  ;; function, so the menu item is a submenu.  Only the variable reaches
  ;; this image through the bootstrap's selective loaddefs read.
  (when (and (boundp 'menu-bar-bookmark-map) (not (fboundp 'menu-bar-bookmark-map)))
    (defalias 'menu-bar-bookmark-map menu-bar-bookmark-map))
  ;; GNU's loaddefs.el binds these mode variables at dump time; the
  ;; vendored loaddefs.el has no entry for their libraries.  Libraries
  ;; read them before loading view.el, ruler-mode.el or desktop.el.
  (defvar-local view-mode nil "Non-nil if View mode is enabled.")
  (defvar-local ruler-mode nil "Non-nil if Ruler mode is enabled.")
  (defvar-local desktop-save-buffer nil
    "When non-nil, save buffer status in desktop file.")
  ;; These .elc files use the full loader installed by the bundle.
  (let ((cl-macs (nemacs-runtime-image-preload--gnu-file
                  repo-root "emacs-lisp/emacs-lisp/cl-macs.el"))
        (subr-x (concat repo-root "/vendor/emacs-lisp/emacs-lisp/subr-x.elc")))
    (when (string-suffix-p ".elc" cl-macs)
      ;; Keep the verified native selectors when the compiled CL library
      ;; publishes the same GNU definitions.
      (let (saved)
        (when (fboundp 'nelisp-nc--convert)
          (dolist (name '(cl--loop-handle-accum cl-struct-slot-value))
            (let ((source (symbol-function name)))
              (when (and (interpreted-function-p source)
                         (or (not (nemacs-runtime-image-preload--row-needs-convert-p name))
                             (nemacs-runtime-image-preload--reconvert-row name)))
                (push (cons name source) saved)))))
        (nemacs-runtime-image-preload--load-source-file cl-macs)
        (dolist (entry saved)
          (fset (car entry) (cdr entry)))))
    (when (file-readable-p subr-x)
      (nemacs-runtime-image-preload--load-source-file subr-x)))
  (nemacs-runtime-image-preload--install-process-core)
  (require 'nemacs-main)
  (load (concat repo-root "/scripts/nemacs-runtime-frame-tab-preload.el")
        nil 'no-message t t)
  (nemacs-runtime-image-preload--install-daily-driver-core)
  ;; The bootstrap can replay rx's definitions and feature as data,
  ;; bypassing the normal after-load callback used by a bare reader.
  (when (featurep 'rx)
    (nlre--install-rx-cache))
  ;; Native searches read the case owner; they cannot create it.
  (nlre--nat-case-owner-ensure)
  ;; The GUI image later loads GNU's Windows-specific standard filename
  ;; converter while expanding `files.el'. Load the genuine stock libraries
  ;; now, after the NeLisp base exists and before GNU consumers are loaded.
  (when (eq system-type 'windows-nt)
    (unless (featurep 'nelisp-native-windows)
      (nemacs-runtime-image-preload--load-source-file
       (concat repo-root "/lisp/nelisp-native-windows.el")))
    (unless (featurep 'w32-vars)
      (nemacs-runtime-image-preload--load-source-file
       (concat repo-root "/vendor/emacs-lisp/w32-vars.el")))
    ;; w32-fns.el does not provide its own feature; its standard filename
    ;; converter is the reliable marker that the source has already loaded.
    (unless (fboundp 'w32-convert-standard-filename)
      (nemacs-runtime-image-preload--load-source-file
       (concat repo-root "/vendor/emacs-lisp/w32-fns.el"))))
  ;; GNU's loadup queues Custom declarations whose setters may call modes
  ;; defined later in the same file. Finish that queue once all libraries
  ;; are defined, before this batch image starts accepting user calls.
  (let ((custom-delayed-init-variables nil))
    (nemacs-runtime-image-preload--load-gnu-libraries repo-root)
    (let ((settings (nreverse custom-delayed-init-variables))
          (custom-delayed-init-variables t))
      (mapc #'custom-reevaluate-setting settings)))
  ;; The bootstrap selectively loads GNU loaddefs, and may miss this legacy
  ;; alias even though the canonical command autoload is present.  Preserve
  ;; the exact vendor alias and its obsolete metadata without loading FTP.
  (unless (fboundp 'ange-ftp-re-read-dir)
    (define-obsolete-function-alias 'ange-ftp-re-read-dir
      #'ange-ftp-reread-dir "29.1"))
  ;; The baked GNU `emacs-lisp-mode' uses `lisp-indent-function'.  In the
  ;; standalone image the generated `dolist' macro can lack GNU's standard
  ;; indentation property; seed it after GNU libraries load, preserving any
  ;; explicit property installed by another package or the user.
  (when (and (fboundp 'put)
             (not (get 'dolist 'lisp-indent-function)))
    (put 'dolist 'lisp-indent-function 1))
  (with-eval-after-load 'bytecomp
    (dolist (symbol nemacs-runtime--deferred-byte-compile)
      (byte-compile symbol))
    (setq nemacs-runtime--deferred-byte-compile nil)
    ;; Keep the GNU provider in bytecode so package loading does not trigger
    ;; lazy FX compilation of this frequently called deferred-load function.
    (when (interpreted-function-p (symbol-function 'eval-after-load))
      (byte-compile 'eval-after-load))
    ;; GNU's default command-completion predicate queries these definitions
    ;; for every command. Prefer a matching harvested row; the seed image
    ;; still uses bytecode when the final row is not available yet.
    (when (interpreted-function-p (symbol-function 'command-modes))
      (let ((log (generate-new-buffer " *command-modes compiler log*")))
        (unwind-protect
            (let ((byte-compile-log-buffer (buffer-name log)))
              (byte-compile 'emacs-cc-command-modes-1--literal)
              (unless (and (fboundp 'nelisp-nc-select)
                           (let* ((fn (nelisp--closure-cons
                                       (symbol-function 'command-modes)))
                                  (body (and (consp fn) (nthcdr 3 fn)))
                                  (state (and body (gethash body nelisp--fx-table))))
                             ;; A few early calls may leave a countdown.
                             ;; Registration needs a vacant slot, as in the
                             ;; batch FX warmup below.
                             (when (integerp state) (remhash body nelisp--fx-table))
                             (nelisp--fx-register 'command-modes)
                             (nelisp-nc-select 'command-modes 'native)))
                (byte-compile 'command-modes)))
          (kill-buffer log)))))
  ;; GNU files.el supplies the full truename walk.  On Linux the local
  ;; fast path can verify an existing spelling with a path descriptor.
  (when (and (eq system-type 'gnu/linux)
             (fboundp 'nelisp--target-arch-code)
             (= (nelisp--target-arch-code) 0))
    (with-eval-after-load 'tramp
      (setq files--truename-tramp-completion
            (symbol-function 'tramp-completion-file-name-handler)))
    (with-eval-after-load 'bytecomp
      ;; Keep the first tilde expansion off the interpreter as well as the
      ;; verified local operations that follow it.
      (dolist (function '(nelisp--file-name-trim-directory
                          nelisp--file-name-environment-home
                          nelisp--file-name-user-home
                          nelisp--expand-file-name-tilde
                          nelisp--expand-file-name-posix
                          nelisp--file-name-tilde-p
                          nelisp--expand-local-tilde
                          nelisp--expand-local-home-file-name))
        (let ((source (symbol-function function)))
          (unless (byte-code-function-p source)
            (let ((code (byte-compile source)))
              (when (byte-code-function-p code)
                (fset function code))))))
      (files--install-truename-dispatcher)))
  (nelisp--initialize-eln-abi)
  (nelisp--initialize-native-cache-path)
  (autoload 'comp-el-to-eln-filename "emacs-cc-comp-1")
  ;; GNU loadup publishes this option even when no trampolines have run.
  (setq native-comp-enable-subr-trampolines t)
  ;; Source loading uses the GNU bytecode for file-name-sans-extension.
  ;; Only install the literal scan for the extension query.
  (defalias 'file-name-extension #'files--file-name-extension)
  ;; Keep the r147 eager cohort; deferral is a separate performance change.
  (nemacs-runtime-image-preload--load-source-file
   (nemacs-runtime-image-preload--gnu-file repo-root "emacs-lisp/tab-line.el"))
  ;; GNU loadup reads it after menu-bar.el: it fills the Tools and File menus.
  (nemacs-runtime-image-preload--load-source-file
   (nemacs-runtime-image-preload--gnu-file repo-root "emacs-lisp/vc/ediff-hook.el"))
  ;; vc-hooks.el has defined its menu entry by now.
  (emacs-parity-shims--install-vc-tools-menu)
  (emacs-init--synchronize-command-surface)
  ;; Publish the default from GNU newcomment.el after the reader's early
  ;; buffer-local variable initialization has supplied a provisional value.
  (custom-reevaluate-setting 'comment-column)
  ;; textprop.c makes this variable buffer-local when set, so the entry that
  ;; fill.el adds while it is preloaded stays in the loading buffer: GNU
  ;; starts with this default, and `fill-space' is inherited as other
  ;; properties are.
  (kill-local-variable 'text-property-default-nonsticky)
  (setq-default text-property-default-nonsticky
                '((composition . t) (syntax-table . t) (display . t)))
  ;; GNU loads disp-table.el on demand, and loading makes the table: it
  ;; starts with nil, and columns are counted without looking in a table.
  (setq standard-display-table nil
        features (delq 'disp-table features))
  ;; The two commands that use the table without making one.
  (dolist (command '(prettify-special-glyphs-mode
                     standard-display-by-replacement-char))
    (fmakunbound command)
    (autoload command "disp-table" nil t))
  (advice-add 'substitute-command-keys :around
              #'emacs-keymap-builtins--substitute-command-keys)
  (when (fboundp 'nelisp--char-table-epoch)
    (setq emacs-font-lock-builtins--default-syntactic-fontifier
          (symbol-function 'font-lock-default-fontify-syntactically))
    (add-hook 'text-mode-hook
              #'emacs-font-lock-builtins--enable-text-syntax-shortcut))
  (add-hook 'org-mode-hook #'emacs-font-lock-builtins--enable-org-syntax-cache)
  (when (and (fboundp 'elisp--font-lock-flush-elisp-buffers)
             (fboundp 'font-lock-flush))
    (setq emacs-font-lock-builtins--default-flush (symbol-function 'font-lock-flush))
    (fset 'elisp--font-lock-flush-elisp-buffers
          'emacs-font-lock-builtins--flush-elisp-buffers-if-active)
    (nemacs-runtime-defer-byte-compile
     '(emacs-font-lock-builtins--no-local-bindings-p
       emacs-font-lock-builtins--flush-elisp-buffers-if-active)))
  (nemacs-runtime-image-preload--install-bytecomp-rows repo-root)
  (nemacs-runtime-image-preload--reassert-process-bridge)
  (emacs-command-loop-builtins--register-command-specs)
  ;; Reinit preparation requires bytecomp too. Load it before reconverting
  ;; rows: its compiler macros otherwise arrive after this pass and leave
  ;; the scanners on early FX records that do not match the native rows.
  (require 'bytecomp)
  ;; Finish pending shared providers while baking, preserving installed code.
  (when (nelisp--fx-active-p)
    (dolist (function '(face-attribute set-syntax-table
                        ;; GNU's terminal path of frame-set-background-mode
                        ;; does not reach these while baking (the batch frame
                        ;; answers framep t), but graphic frames use them.
                        face-background face-foreground
                        face-attribute-specified-or
                        cl--generic-dispatches--inliner
                        file-name-case-insensitive-p locate-file-internal
                        turn-on-eldoc-mode emacs-cc-print-1--echo-stream-p
                        emacs-cc-print-1--native-princ
                        emacs-cc-search-1--original-end-of-line
                        cl--builtin-type-p cl--struct-name-p cl-every
                        custom--sort-vars custom--sort-vars-1 custom-set-default
                        custom-theme-p custom-theme-set-variables defvar-local
                        emacs-syntax-table--comment-ending-at
                        image-search-load-path nelisp--event-make-ctrl-char
                        nelisp--secure-hash-helper nemacs-main-kill
                        ;; Buffer disposal reaches this shared window helper.
                        ;; Do not let a residual countdown compile its constructor
                        ;; during the first edit instead of while baking the image.
                        emacs-cc-census-display-b34window01--minibuffer-window
                        ;; Decode dispatch is a shared primitive provider, not
                        ;; an optional frontend. Finish its pending FX compile
                        ;; before the first coding operation as well.
                        emacs-cc-coding-4--decode-coding-string
                        ;; GNU language providers remain installed even while
                        ;; their optional frontends are lazy. Prepare their
                        ;; existing code without switching language or input method.
                        prefer-coding-system reset-language-environment
                        set-language-environment-coding-systems
                        set-language-environment-input-method
                        set-language-environment-nonascii-translation
                        emacs-cc-search-1--original-forward-line
                        emacs-cc-search-1--original-beginning-of-line
                        beginning-of-line end-of-line
                        ;; The eager cohort used these providers while baking.
                        help--make-usage help--make-usage-docstring
                        help-add-fundoc-usage rx--translate-rep rx--translate-symbol
                        ;; Prepare shared key dispatch before the first
                        ;; input-method activation.
                        emacs-keymap-builtins--key-binding
                        ;; Preserve the FFI allocator providers' installed FX
                        ;; tier independently of incidental preload allocations.
                        nl-ffi-memory--map nl-ffi-memory--supported-p
                        nl-ffi-memory--unmap nl-ffi-memory-allocate
                        nl-ffi-memory-release))
      (when (fboundp function)
        (let* ((fn (indirect-function function))
               (fn (if (eq (car-safe fn) 'macro) (cdr fn) fn))
               (closure (and (not (byte-code-function-p fn)) (not (subrp fn))
                             (if (consp fn) fn (nelisp--closure-cons fn))))
               (body (and (eq (car-safe closure) 'closure) (nthcdr 3 closure)))
               (entry (and body (gethash body nelisp--fx-table))))
          (when (and body (not (vectorp entry)))
            ;; FORCE accepts `none', not a warm-up count. The temporary
            ;; interpreter entry also prevents a recursive first-call compile.
            (when (integerp entry) (puthash body 'none nelisp--fx-table))
            (nelisp--fx-register-fn
             (and (nelisp--fx-env-ok-p (nth 1 closure)) function) closure t)
            (unless (vectorp (gethash body nelisp--fx-table))
              (error "Cannot prepare shared FX provider: %S" function))))))
    ;; GNU generic dispatch and non-initial obarray misses use anonymous
    ;; provider templates. Exercise their normal compiler path in disposable
    ;; state, without publishing optional frontends or extra global symbols.
    (when (fboundp 'cl-generic-generalizers)
      (dotimes (_ (1+ nelisp--fx-anon-calls)) (cl-generic-generalizers t)))
    (let ((table (obarray-make)))
      (dotimes (i (1+ nelisp--fx-anon-calls))
        (intern (format "nemacs-preload-%d" i) table))))
  ;; Prepare the shared advice OClosure template and its accessors while
  ;; baking. Otherwise the second fresh file visit compiles it in user work.
  (when (nelisp--fx-active-p)
    (let ((probe (make-symbol "image-advice"))
          (wrapper (lambda (old &rest args) (apply old args))))
      (fset probe (lambda (&rest args) args))
      (unwind-protect
          (progn
            (advice-add probe :around wrapper)
            (dotimes (_ (1+ nelisp--fx-anon-calls))
              (funcall probe 1)
              (advice--car (symbol-function probe))
              (advice--cdr (symbol-function probe)))
            ;; Finish removal's normal compiler path too. A partial warmup
            ;; otherwise crosses its threshold in the first fontification.
            (dotimes (_ (1+ nelisp--fx-anon-calls))
              (advice-remove probe wrapper)))
        (advice-remove probe wrapper)
        (fmakunbound probe))))
  ;; The bootstrap's own definitions of these macros carry no `declare'.
  ;; GNU's (subr.el, subr-x.el, gv.el) give them edebug specs; without one
  ;; edebug leaves a macro's arguments uninstrumented.
  (dolist (entry '((dlet . let)
                   (dolist . ((symbolp form &optional form) body))
                   (ignore-error . t) (ignore-errors . t) (prog2 . t)
                   (save-window-excursion . t) (setq-default . setq)
                   (setq-local . setq) (static-unless . t) (static-when . t)
                   (with-local-quit . t) (with-memoization . (gv-place body))
                   (with-temp-file . t) (with-temp-message . t)))
    (unless (get (car entry) 'edebug-form-spec)
      (put (car entry) 'edebug-form-spec (cdr entry))))
  ;; The pre-bundle table has its own root.  GNU's (elisp-mode.el) inherits
  ;; `lisp-data-mode-syntax-table'; tables made from it (checkdoc's) then
  ;; resolve their entries, and `\\>' matches, as in GNU.
  (when (and (boundp 'lisp-data-mode-syntax-table)
             (not (eq (char-table-parent emacs-lisp-mode-syntax-table)
                      lisp-data-mode-syntax-table)))
    (setq emacs-lisp-mode-syntax-table
          (let ((table (make-syntax-table lisp-data-mode-syntax-table)))
            (modify-syntax-entry ?@ "_" table)
            table)))
  ;; Prepare the common Lisp scanner's shared compiler templates before the
  ;; first user motion, using the existing grammar and general compiler.
  (let ((redirects
         (mapcar (lambda (variable)
                   (cons variable (nelisp--env-globals-op
                                   'variable-entry-slot variable 5)))
                 '(parse-sexp-lookup-properties before-change-functions))))
    (unwind-protect
        (with-temp-buffer
          ;; Prepare grammar code without activating a major mode's hooks.
          (set-syntax-table emacs-lisp-mode-syntax-table)
          (let ((parse-sexp-lookup-properties t)
                (parse-sexp-ignore-comments t)
                (syntax-propertize-function #'elisp-mode-syntax-propertize))
            (insert "(progn ; comment\n (list 1 \"text\"))\n")
            (dotimes (_ (1+ nelisp--fx-anon-calls))
              (goto-char (point-min))
              (forward-sexp)
              (backward-sexp))))
      ;; The private buffer is gone. Do not leave a newly localized global
      ;; on the slower lookup path when it has no surviving local bindings.
      ;; Existing redirects and any live bindings remain untouched.
      (dolist (entry redirects)
        (unless (cdr entry)
          (let ((current (nelisp--env-globals-op
                          'variable-entry-slot (car entry) 5)))
            (when (and (vectorp current) (null (aref current 1)))
              (nelisp--env-globals-op
               'variable-entry-slot-set (car entry) (cons 5 nil))))))))
  ;; The shared search dispatcher also owns anonymous templates. Prepare
  ;; those in a disposable buffer while baking, as the eager frontends did.
  (with-temp-buffer
    (insert "a b\nc\n")
    (dotimes (_ (1+ nelisp--fx-anon-calls))
      (goto-char (point-max))
      (search-backward "b" nil t)))
  ;; Deferring the optional frontend must not leave the GNU sequence
  ;; dispatcher interpreted merely because it was no longer exercised.
  (when (interpreted-function-p (symbol-function 'seq-take-while))
    (byte-compile 'seq-take-while))
  ;; GNU inline expansion may byte-compile this shared predicate while
  ;; preparing other providers. Restore only its authenticated native row.
  (nemacs-runtime-image-preload--install-bytecomp-rows repo-root '(autoloadp))
  (require 'emacs-completion-quote)
  (nemacs-runtime-image-preload--retry-stale-fx)
  ;; The reconvert compiles can record a fresh `none' behind them; one more
  ;; bounded pass (itself at most 4 rounds) repairs those.
  (when (nemacs-runtime-image-preload--reconvert-native-rows)
    (nemacs-runtime-image-preload--retry-stale-fx))
  ;; The text-properties-at facade captures the prelude reader under a
  ;; private name. Its native row is keyed by the original GNU name.
  (when (boundp 'nelisp-nc--table)
    (dolist (pair '((text-properties-at . emacs-buffer-builtins--native-text-properties-at)))
      (let ((name (car pair)) (provider (cdr pair)))
        (when (and (assq name nelisp-nc--table)
                   (fboundp provider)
                   (nemacs-runtime-image-preload--row-needs-convert-p provider))
          (let ((facade (symbol-function name)))
            (unwind-protect
                (progn
                  (fset name (symbol-function provider))
                  (nemacs-runtime-image-preload--reconvert-row name))
              (fset name facade)))))))
  (when (fboundp 'nelisp--aot-refresh-expander-rows)
    (nelisp--aot-refresh-expander-rows))
  ;; The incremental image bake reaches this exact completion boundary after
  ;; GNU mule-cmds loads and before the dump or any user init is written/run.
  (when (fboundp 'nelisp--ucs-record-gnu-functions)
    (nelisp--ucs-record-gnu-functions (symbol-file 'ucs-names 'defun)))
  ;; Documentation lookups during the first library load can exhaust the
  ;; generic dispatcher's FX countdown. Finish it while baking the image.
  (let* ((fn (symbol-function 'function-documentation))
         (remaining (and (boundp 'nelisp--fx-table)
                         (nelisp--closure-p fn)
                         (gethash (nthcdr 3 (nelisp--closure-cons fn))
                                  nelisp--fx-table))))
    (when (integerp remaining)
      (dotimes (_ remaining)
        (function-documentation #'ignore))))
  ;; Complete shared UTF-8 decoder preparation while baking.
  (dotimes (_ 32)
    (decode-coding-string (unibyte-string 65 230 151 165) 'utf-8))
  (when (fboundp 'emacs-eval--install-macroexp-shortcuts)
    (emacs-eval--install-macroexp-shortcuts))
  (setq load-path (nemacs-runtime-image--deduplicate-load-path load-path))
  (nemacs-runtime-image--ascii-case-table)
  (nemacs-runtime-image--record-library-paths repo-root)
  t)

(defun nemacs-runtime-image-preload--retry-stale-fx-pass ()
  "One pass over every closure function; answer how many it repaired.
A `none' entry is compiled again; an entry absent from the table and not
queued for compilation is queued."
  (let ((recovered 0))
    (dolist (sym (nelisp--intern-table-symbols))
      (condition-case nil
          (when (fboundp sym)
            (let* ((fn (symbol-function sym))
                   (cell (and (nelisp--closure-p fn) (not (subrp fn))
                              (nelisp--closure-cons fn))))
              (when (and (consp cell) (eq (car cell) 'closure))
                (let* ((body (nthcdr 3 cell))
                       (state (gethash body nelisp--fx-table 'nemacs--fxr-absent)))
                  (cond
                   ((eq state 'none)
                    (nelisp--fx-register-fn sym fn t)
                    (when (vectorp (gethash body nelisp--fx-table))
                      (setq recovered (1+ recovered))))
                   ;; Never compiled and not queued either: its first call
                   ;; would record `none'.  Queue it so that call compiles.
                   ((and (eq state 'nemacs--fxr-absent)
                         (fboundp 'nelisp--fx-defer)
                         (not (gethash body nelisp--fx-pending)))
                    (nelisp--fx-defer sym)
                    (when (gethash body nelisp--fx-pending)
                      (setq recovered (1+ recovered)))))))))
        (error nil)))
    recovered))

(defun nemacs-runtime-image-preload--retry-stale-fx ()
  "Repair stale word-VM entries of named functions.
`nelisp--fx-first-call' ends by recording `none' for a body it neither
queued nor compiled (a function first called before the compile machinery
was ready, or defined after the registration hooks and first called while a
precondition failed), and nothing retries it: the function then runs in the
interpreter for the whole life of the image, while an anonymous clone of the
same body compiles and runs 1.4x faster (closure gap, state-perf F210).  A
runtime-image replay never runs `nelisp--fx-warm-for-dump', so it kept ~200
such entries (forward-word 1.6x slower than the flat dump, F212).  A body
never compiled and not queued (`nelisp--fx-pending') gets the same `none' at
its first call, so it is queued instead.  Force one registration per `none'
function; bodies the VM still declines stay `none'.  The compiler applies helper functions while it runs, which can
record a fresh `none' behind the pass, so repeat (at most 4 passes) until a
pass recovers nothing.  Answer the total recovered, or nil off the NeLisp
runtime."
  (when (and (fboundp 'nelisp--intern-table-symbols)
             (fboundp 'nelisp--fx-register-fn)
             (fboundp 'nelisp--closure-cons)
             (boundp 'nelisp--fx-table)
             (hash-table-p nelisp--fx-table))
    (let ((total 0) (pass 0) (n 1))
      (while (and (> n 0) (< pass 4))
        (setq n (nemacs-runtime-image-preload--retry-stale-fx-pass)
              total (+ total n)
              pass (1+ pass)))
      total)))

(defun nemacs-runtime-image-preload--tree-mentions-p (tree names)
  "Non-nil when the cons TREE contains a symbol of NAMES.  Iterative walk."
  (let ((todo (list tree)) (found nil))
    (while (and todo (not found))
      (let ((x (pop todo)))
        (cond
         ((consp x)
          (while (consp x)
            (if (consp (car x)) (push (car x) todo)
              (when (memq (car x) names) (setq found t)))
            (setq x (cdr x)))
          (when (and x (symbolp x) (memq x names)) (setq found t)))
         ((and x (symbolp x) (memq x names)) (setq found t)))))
    found))

;; F420: a row is wanted when its CURRENT closure has no native record, whatever
;; `nelisp-nc--converted' says (the bootstrap re-emits stdlib functions, so a name
;; can stay listed as converted while its new closure runs on the word VM).
(defun nemacs-runtime-image-preload--row-closure (name)
  "Return NAME's source closure, including a macro or advised original.
Advice retains the original callable outside the public function cell.  Its
FX countdown must be settled before dumping, just like an unwrapped row."
  (let ((fn (symbol-function name)))
    (when (eq (car-safe fn) 'macro) (setq fn (cdr fn)))
    (when (fboundp 'advice--cd*r) (setq fn (advice--cd*r fn)))
    (nelisp--closure-cons fn)))

(defun nemacs-runtime-image-preload--row-needs-convert-p (name)
  "Non-nil when NAME's current closure lacks a native record.
Record slot 1 <= -16 is native; any other slot 1 or a missing or non-vector
record is not.  A function that is not a closure is left alone (nil)."
  (let ((cell (ignore-errors (nemacs-runtime-image-preload--row-closure name))))
    (when (eq (car-safe cell) 'closure)
      (let ((rec (gethash (nthcdr 3 cell) nelisp--fx-table)))
        (not (and (vectorp rec) (integerp (aref rec 1)) (<= (aref rec 1) -16)))))))

(defun nemacs-runtime-image-preload--install-bytecomp-rows (repo-root &optional only)
  "Select matching native rows from GNU source in the baked image.
With ONLY, select just those names, leaving other compiler providers intact."
  (when (bound-and-true-p nelisp-nc--table)
    (dolist (entry '((nil "subr.el" autoloadp)
                     (nil "emacs-lisp/lisp.el" forward-sexp-default-function)
                     (bytecomp "emacs-lisp/bytecomp.el"
                               byte-compile-fdefinition byte-compile-variable-ref
                               byte-compile-out)
                     (byte-opt "emacs-lisp/byte-opt.el" byte-optimize-let-form)))
      (let ((names (seq-filter (lambda (name)
                                 (and (assq name nelisp-nc--table)
                                      (or (memq name only)
                                          (and (null only) (not (eq name 'autoloadp))))))
                               (cddr entry))))
        (when names
          (when (car entry) (require (car entry)))
          (let ((source
                 (with-temp-buffer
                   (insert-file-contents
                    (expand-file-name (concat "vendor/emacs-lisp/" (cadr entry)) repo-root))
                   (buffer-string)))
                (case-fold-search nil))
            ;; Read only the selected definitions so unrelated names are not
            ;; interned. String input also leaves the buffer reader's lazy FX
            ;; countdown at its normal startup value.
            (dolist (name names)
              (let* ((pattern (concat "^(def\\(?:un\\|subst\\) " (regexp-quote (symbol-name name))
                                      "[ \t\n]+("))
                     (start (string-match pattern source))
                     (form (and start (car (read-from-string source start)))))
                (when (and (memq (car-safe form) '(defun defsubst)) (eq (cadr form) name))
                  (let ((original (symbol-function name))
                        (probe (make-symbol "bytecomp-source"))
                        (installed nil))
                    (eval (cons 'defun (cons probe (cddr form))) t)
                    (unwind-protect
                        (progn
                          (fset name (symbol-function probe))
                          (setq installed
                                (nemacs-runtime-image-preload--reconvert-row name)))
                      (unless installed (fset name original)))))))))))))

(defun nemacs-runtime-image-preload--reconvert-row (name)
  "Compile NAME again from its closure and convert it; non-nil when converted.
The record NAME had (fx table, pending entry, converted membership) is
restored when the new registration fails or leaves a non-vector record, so a
failed attempt never demotes a row that was fine before."
  (let* ((cell (nemacs-runtime-image-preload--row-closure name)))
    (when (eq (car-safe cell) 'closure)
      (let* ((body (nthcdr 3 cell))
             (absent (make-symbol "absent"))
             (old (gethash body nelisp--fx-table absent))
             (old-pending (if (hash-table-p nelisp--fx-pending)
                              (gethash body nelisp--fx-pending absent)
                            absent))
             (was-converted (and (memq name nelisp-nc--converted) t))
             (ok nil))
        (remhash body nelisp--fx-table)
        (when (hash-table-p nelisp--fx-pending)
          (remhash body nelisp--fx-pending))
        ;; A stale membership must not hide the retry; restored below on failure.
        (when was-converted
          (setq nelisp-nc--converted (delq name nelisp-nc--converted)))
        (condition-case nil
            (progn
              ;; Register the actual original: NAME's public cell may be
              ;; advice, while its retained source body owns this FX row.
              (nelisp--fx-register-fn name cell)
              (nelisp-nc--convert name cell)
              (let ((record (gethash body nelisp--fx-table)))
                (setq ok (and (memq name nelisp-nc--converted)
                              (vectorp record) (integerp (aref record 1))
                              (<= (aref record 1) -16)
                              t))))
          (error nil))
        (unless ok
          (if (eq old absent)
              (remhash body nelisp--fx-table)
            (puthash body old nelisp--fx-table))
          (when (and (hash-table-p nelisp--fx-pending)
                     (not (eq old-pending absent)))
            (puthash body old-pending nelisp--fx-pending))
          (when (and was-converted (not (memq name nelisp-nc--converted)))
            (push name nelisp-nc--converted)))
        ok))))

(defun nemacs-runtime-image-preload--reconvert-native-rows ()
  "Re-register every native-row function whose current record is not native; answer how many.
A row function is compiled for the word VM when it is first called, which
for `nconc' happens during the prelude load, before `cddr' is defined: its
code then holds `cddr' as a closure call, `nelisp-nc--code-same-p' rejects
the native row, and nothing converts it again once `cddr' exists, so it
stays on the word VM for the whole life of the image (F284: nconc 0.8 us
native vs 2.0 us VM, string-clean-whitespace 1.9x slower).  Drop the stale
table and pending entries, compile the function again now that its callees
exist, and convert it.  A converted row whose body mentions a function just
converted (`mapcan' applies `nconc') is compiled and converted once more so
that it links to the new record (mapcan stayed at 4.5 us, 2.3 us after).
One pass over `nelisp-nc--table' plus one over the dependents, no loop at
call time; a row the compiler or the fxir match still declines stays as it
was.  Answer the number of rows converted, or nil off the NeLisp runtime."
  (when (and (boundp 'nelisp-nc--table) nelisp-nc--table
             (boundp 'nelisp-nc--converted)
             (fboundp 'nelisp-nc--convert)
             (fboundp 'nelisp--fx-register-fn)
             (fboundp 'nelisp--closure-cons)
             (boundp 'nelisp--fx-table)
             (hash-table-p nelisp--fx-table))
    (let ((fixed nil) (n 0))
      (dolist (row nelisp-nc--table)
        (let ((name (car row)))
          (when (and (symbolp name) (not (memq :mutant row))
                     (fboundp name)
                     (nemacs-runtime-image-preload--row-needs-convert-p name))
            (condition-case nil
                (when (nemacs-runtime-image-preload--reconvert-row name)
                  (push name fixed)
                  (setq n (1+ n)))
              (error nil)))))
      (when fixed
        (dolist (row nelisp-nc--table)
          (let ((name (car row)))
            (when (and (symbolp name) (not (memq :mutant row))
                       (fboundp name) (memq name nelisp-nc--converted)
                       (not (memq name fixed)))
              (condition-case nil
                  (let ((cell (nemacs-runtime-image-preload--row-closure name)))
                    (when (and (eq (car-safe cell) 'closure)
                               (nemacs-runtime-image-preload--tree-mentions-p
                                (nthcdr 3 cell) fixed))
                      (nemacs-runtime-image-preload--reconvert-row name)))
                (error nil))))))
      n)))

(defun nemacs-runtime-image-preload--reassert-process-bridge ()
  "Re-point the public process entry points at the `emacs-process' facade.
Later vendor/prelude loads can replace `shell-command-to-string' with the
GNU definition, which needs a buffer-valued `standard-output' that NeLisp's
`with-output-to-string' does not provide.  The facade versions capture
output into ec-buffers correctly."
  (dolist (pair '((shell-command-to-string
                   . emacs-process-shell-command-to-string)
                  (call-process . emacs-process-call-process)
                  (call-process-region . emacs-process-call-process-region)
                  (process-file . emacs-process-process-file)))
    (when (fboundp (cdr pair))
      (fset (car pair) (symbol-function (cdr pair))))))

(defun nemacs-runtime-image-preload-interactive (repo-root bootstrap-file)
  "Preload the interactive TUI entry into the current NeLisp image."
  (nemacs-runtime-image-preload-batch repo-root bootstrap-file)
  (require 'emacs-tui-backend)
  (require 'emacs-tui-event)
  (require 'emacs-redisplay)
  (nemacs-main--init-keymap)
  (nemacs-main--prepare-tui-state)
  t)

(defun nemacs-runtime-image-preload-vendor-core (repo-root bootstrap-file)
  "Preload the daily-driver vendor core lane into the current image.

This currently bakes lightweight daily-driver feature surfaces after
the Layer-2 substrate is loaded.  It is intentionally separate from
the default batch image while the vendor surface is still expanding."
  (nemacs-runtime-image-preload-batch repo-root bootstrap-file)
  (nemacs-runtime-image-preload-vendor-core-extension)
  t)

(defun nemacs-runtime-image-preload-vendor-core-extension ()
  "Extend an already-baked base runtime image with vendor core modules."
  (nemacs-runtime-image-preload--install-daily-driver-core))

(defun nemacs-runtime-image-preload--install-daily-driver-core ()
  "Install daily-driver feature facades into the current runtime image."
  (nemacs-runtime-image-preload--install-help-core)
  (nemacs-runtime-image-preload--install-ielm-core)
  (nemacs-runtime-image-preload--install-minibuffer-core)
  (nemacs-runtime-image-preload--install-dev-nav-core)
  (nemacs-runtime-image-preload--install-shell-core)
  (nemacs-runtime-image-preload--install-process-core)
  (nemacs-runtime-image-preload--install-frame-core)
  (nemacs-runtime-image-preload--install-tab-core)
  (nemacs-runtime-image-preload--install-support-core)
  (require 'charprop)
  t)

(defun nemacs-runtime-image-preload--install-file-command (public target)
  "Install PUBLIC as a lazy wrapper around TARGET.
The wrapper is quoted data instead of a closure so source-v1 images can
replay it in runtimes with minimal closure support."
  (unless (nemacs-runtime-image-preload--function-cell-live-p public)
    (fset public
          (list 'lambda '(&rest args)
                '(require 'files-standalone-buffer)
                (list 'apply (list 'quote target) 'args)))))

(defun nemacs-runtime-image-preload--function-cell-live-p (symbol)
  "Return non-nil when SYMBOL has a usable function cell."
  (and (fboundp symbol)
       (condition-case nil
           (symbol-function symbol)
         (error nil))))

(defun nemacs-runtime-image-preload--install-help-command (public)
  "Install PUBLIC as a lazy wrapper around `emacs-help'."
  (unless (nemacs-runtime-image-preload--function-cell-live-p public)
    (fset public
          (list 'lambda '(&rest args)
                '(require 'emacs-help)
                (list 'apply (list 'quote public) 'args)))))

(defun nemacs-runtime-image-preload--install-help-core ()
  "Install the remaining help command facade."
  ;; `describe-function', `describe-variable' and `describe-symbol' are GNU
  ;; help-fns.el's (autoloaded from loaddefs); only `describe-key' is still
  ;; rendered by `emacs-help'.
  (nemacs-runtime-image-preload--install-help-command 'describe-key)
  t)

(defun nemacs-runtime-image-preload--install-module-command
    (public feature target)
  "Install PUBLIC as a lazy wrapper requiring FEATURE and calling TARGET."
  (unless (nemacs-runtime-image-preload--function-cell-live-p public)
    (fset public
          (list 'lambda '(&rest args)
                (list 'require (list 'quote feature))
                (list 'apply (list 'quote target) 'args)))))

(defun nemacs-runtime-image-preload--install-ielm-core ()
  "Leave `ielm' to GNU ielm.el, autoloaded from loaddefs.
The former wrappers pointed `ielm' and `ielm-send-input' at the
`emacs-ielm' module and provided a fake `ielm' feature."
  t)

(defun nemacs-runtime-image-preload--install-minibuffer-core ()
  "Install the minimal `minibuffer' daily-driver surface."
  (unless (featurep 'minibuffer)
    (nemacs-runtime-image-preload--install-module-command
     'completing-read 'emacs-minibuffer-builtins 'completing-read)
    (unless (fboundp 'minibuffer-complete)
      (fset 'minibuffer-complete '(lambda () nil)))
    (unless (fboundp 'minibuffer-complete-and-exit)
      (fset 'minibuffer-complete-and-exit
            #'(lambda ()
               (require 'emacs-minibuffer-builtins)
               (exit-minibuffer))))
    (provide 'minibuffer))
  t)

(defun nemacs-runtime-image-preload--install-dev-nav-core ()
  "Install lazy entry points for the NeLisp navigation modules."
  (nemacs-runtime-image-preload--install-module-command
   'emacs-imenu-create-index 'emacs-imenu 'emacs-imenu-create-index)
  (nemacs-runtime-image-preload--install-module-command
   'emacs-imenu 'emacs-imenu 'emacs-imenu)
  ;; `xref-find-definitions' and friends are GNU xref.el's (autoloaded
  ;; from loaddefs); only the emacs-xref names are wrapped here.
  (unless (featurep 'xref)
    (nemacs-runtime-image-preload--install-module-command
     'emacs-xref-find-definitions
     'emacs-xref
     'emacs-xref-find-definitions)
    (nemacs-runtime-image-preload--install-module-command
     'emacs-xref-pop-marker-stack
     'emacs-xref
     'emacs-xref-pop-marker-stack))
  (nemacs-runtime-image-preload--install-module-command
   'emacs-compile-run 'emacs-compile 'emacs-compile-run)
  (nemacs-runtime-image-preload--install-module-command
   'emacs-compile-errors 'emacs-compile 'emacs-compile-errors)
  (nemacs-runtime-image-preload--install-module-command
   'emacs-compile-next-error 'emacs-compile 'emacs-compile-next-error)
  (nemacs-runtime-image-preload--install-module-command
   'emacs-vc-status 'emacs-vc 'emacs-vc-status)
  (nemacs-runtime-image-preload--install-module-command
   'emacs-vc-diff 'emacs-vc 'emacs-vc-diff)
  (nemacs-runtime-image-preload--install-module-command
   'emacs-vc-print-log 'emacs-vc 'emacs-vc-print-log)
  (nemacs-runtime-image-preload--install-module-command
   'emacs-vc-dir 'emacs-vc 'emacs-vc-dir)
  (nemacs-runtime-image-preload--install-module-command
   'emacs-vc-annotate 'emacs-vc 'emacs-vc-annotate)
  (nemacs-runtime-image-preload--install-module-command
   'emacs-vc-revision-diff 'emacs-vc 'emacs-vc-revision-diff)
  t)

(defun nemacs-runtime-image-preload--install-shell-core ()
  "Install the prefixed shell entry points."
  (unless (featurep 'emacs-symbol)
    (require 'emacs-symbol))
  ;; `shell' and `shell-mode' are GNU shell.el's (autoloaded from
  ;; loaddefs); only the emacs-shell names are wrapped here.
  (unless (featurep 'shell)
    (unless (boundp 'emacs-shell-buffer-name)
      (defvar emacs-shell-buffer-name "*shell*"))
    (nemacs-runtime-image-preload--install-module-command
     'emacs-shell 'emacs-shell 'emacs-shell)
    (nemacs-runtime-image-preload--install-module-command
     'emacs-shell-mode 'emacs-shell 'emacs-shell-mode)
    (nemacs-runtime-image-preload--install-module-command
     'emacs-shell-send-input 'emacs-shell 'emacs-shell-send-input))
  t)

(defun nemacs-runtime-image-preload--install-process-core ()
  "Install process API facades without source `load'.

The source-v1 runtime image records `setq' and `fset' reliably, while
full source `defun' forms may not replay into a fresh standalone reader.
Keep this surface as data lambdas so runtime images expose the
`emacs-process' boundary even before NeLisp's real subprocess primitives are
bound.  When `nelisp-process-*' or legacy `nelisp-*' delegates exist they are
used; otherwise synchronous calls return a failure status instead of aborting
image startup."
  (let* ((base (and (boundp
                     'nemacs-runtime-image-preload--script-directory)
                    nemacs-runtime-image-preload--script-directory))
         (preload (and base
                       (expand-file-name
                        "nemacs-runtime-process-preload.el" base))))
    (when (and preload (file-readable-p preload)
               ;; The bootstrap bundle's implementation captures process
               ;; output through the async NeLisp primitives.  Do not replay
               ;; the weaker pre-bootstrap fallback over that surface.
               (not (and (fboundp 'emacs-process-call-process)
                         (fboundp 'emacs-process-call-process-region)
                         (fboundp
                          'emacs-process--standalone-call-process)))
               ;; In host Emacs the native subr `make-process' already
               ;; exists; loading the source-v1 preload would clobber it
               ;; (and the other unprefixed process primitives) with wrapper
               ;; lambdas that re-enter `emacs-process-*' and recurse.  Only
               ;; load the preload when there is no native subr to preserve
               ;; (= a real standalone reader / runtime image).
               (not (and (fboundp 'make-process)
                         (fboundp 'subrp)
                         (subrp (symbol-function 'make-process)))))
      (load preload nil 'no-message)))
  (unless (boundp 'shell-file-name)
    (defvar shell-file-name "/bin/sh"))
  (unless (boundp 'shell-command-switch)
    (defvar shell-command-switch "-c"))
  (unless (boundp 'emacs-process-shell-file-name)
    (defvar emacs-process-shell-file-name "/bin/sh"))
  (unless (boundp 'emacs-process-shell-command-switch)
    (defvar emacs-process-shell-command-switch "-c"))
  (unless (boundp 'emacs-process-call-process-region-input-file)
    (defvar emacs-process-call-process-region-input-file
      "/tmp/nemacs-call-process-region-input"))
  (unless (boundp 'emacs-process-shell-command-on-region-output-file)
    (defvar emacs-process-shell-command-on-region-output-file
      "/tmp/nemacs-shell-command-on-region-output"))
  (unless (boundp 'emacs-process--fallback-tag)
    (defvar emacs-process--fallback-tag 'emacs-process-fallback))
  (unless (boundp 'emacs-process--fallback-processes)
    (defvar emacs-process--fallback-processes nil))
  (unless (boundp 'emacs-process--fallback-next-pid)
    (defvar emacs-process--fallback-next-pid 10000))
  (unless (fboundp 'emacs-process--fallback-process-p)
    (fset 'emacs-process--fallback-process-p
          #'(lambda (object)
             (if (vectorp object)
                 (if (<= 10 (length object))
                     (eq (aref object 0) emacs-process--fallback-tag)
                   nil)
               nil))))
  (unless (fboundp 'emacs-process--fallback-plist-get)
    (fset 'emacs-process--fallback-plist-get
          #'(lambda (plist prop)
             (let ((value nil)
                   (found nil))
               (while (if plist (not found) nil)
                 (if (eq (car plist) prop)
                     (progn
                       (setq value (car (cdr plist)))
                       (setq found t))
                   (setq plist (cdr (cdr plist)))))
               value))))
  (unless (fboundp 'emacs-process--fallback-buffer)
    (fset 'emacs-process--fallback-buffer
          #'(lambda (buffer)
             (if (if (stringp buffer) (fboundp 'get-buffer-create) nil)
                 (get-buffer-create buffer)
               buffer))))
  (unless (fboundp 'emacs-process--fallback-sentinel-event)
    (fset 'emacs-process--fallback-sentinel-event
          #'(lambda (status)
             (if (if (integerp status) (= status 0) nil)
                 "finished\n"
               (concat "exited abnormally with code "
                       (number-to-string status)
                       "\n")))))
  (unless (fboundp 'emacs-process--fallback-make-process)
    (fset 'emacs-process--fallback-make-process
          #'(lambda (&rest plist)
             (let ((name (or (emacs-process--fallback-plist-get plist :name)
                             "process"))
                   (buffer (emacs-process--fallback-buffer
                            (emacs-process--fallback-plist-get plist :buffer)))
                   (command (emacs-process--fallback-plist-get plist :command))
                   (sentinel (emacs-process--fallback-plist-get
                              plist :sentinel))
                   (filter (emacs-process--fallback-plist-get plist :filter))
                   (pid emacs-process--fallback-next-pid)
                   (process nil)
                   (status 1))
               (setq process
                     (vector emacs-process--fallback-tag name buffer command
                             'run nil filter sentinel nil pid))
               (setq emacs-process--fallback-next-pid
                     (+ emacs-process--fallback-next-pid 1))
               (setq emacs-process--fallback-processes
                     (cons process emacs-process--fallback-processes))
               (setq status
                     (if (if (consp command) (car command) nil)
                         (apply 'call-process
                                (car command) nil buffer nil (cdr command))
                       1))
               (aset process 4 'exit)
               (aset process 5 status)
               (if (functionp sentinel)
                   (funcall sentinel process
                            (emacs-process--fallback-sentinel-event status))
                 nil)
               process))))
  ;; Mirrors nemacs-runtime-process-preload.el: real Emacs `call-process'
  ;; runs the child in `default-directory'; the native primitive spawns in
  ;; the parent's cwd, so wrap with a `cd' shell prefix for local absolute
  ;; directories (exit 127 = shell cannot-execute convention).
  (unless (fboundp 'emacs-process--call-process-cwd)
    (fset 'emacs-process--call-process-cwd
          #'(lambda ()
             (if (boundp 'default-directory)
                 (if (stringp default-directory)
                     (if (> (length default-directory) 0)
                         (if (= (aref default-directory 0) ?/)
                             default-directory
                           nil)
                       nil)
                   nil)
               nil))))
  (unless (fboundp 'emacs-process-call-process)
    (fset 'emacs-process-call-process
          #'(lambda (program &optional infile destination display &rest args)
             (let ((cwd (emacs-process--call-process-cwd)))
               (if cwd
                   (progn
                     (setq args
                           (cons "-c"
                                 (cons "cd \"$1\" || exit 127; shift; exec \"$@\""
                                       (cons "emacs-process-call-process-cwd"
                                             (cons cwd (cons program args))))))
                     (setq program "/bin/sh"))
                 nil)
               (cond
                ((fboundp 'nelisp-process-call-process)
                 (apply 'nelisp-process-call-process
                        program infile destination display args))
                ((fboundp 'nelisp-call-process)
                 (apply 'nelisp-call-process
                        program infile destination display args))
                (t 1))))))
  (unless (fboundp 'call-process)
    (fset 'call-process
          #'(lambda (&rest args)
             (apply 'emacs-process-call-process args))))
  (unless (fboundp 'emacs-process-call-process-region)
    (fset 'emacs-process-call-process-region
          #'(lambda (start end program &optional delete destination display
                          &rest args)
             (cond
              ((fboundp 'nelisp-process-call-process-region)
               (apply 'nelisp-process-call-process-region
                      start end program delete destination display args))
              ((fboundp 'nelisp-call-process-region)
               (apply 'nelisp-call-process-region
                      start end program delete destination display args))
              ((and (fboundp 'buffer-substring-no-properties)
                    (fboundp 'nl-write-file))
               (nl-write-file
                emacs-process-call-process-region-input-file
                (buffer-substring-no-properties start end))
               (when (and delete (fboundp 'delete-region))
                 (delete-region start end))
               (apply 'call-process
                      program
                      emacs-process-call-process-region-input-file
                      destination
                      display
                      args))
              (t 1)))))
  (unless (fboundp 'call-process-region)
    (fset 'call-process-region
          #'(lambda (&rest args)
             (apply 'emacs-process-call-process-region args))))
  (unless (fboundp 'emacs-process-start-process)
    (fset 'emacs-process-start-process
          #'(lambda (name buffer program &rest program-args)
             (emacs-process--fallback-make-process
              :name name
              :buffer buffer
              :command (cons program program-args)))))
  (unless (fboundp 'start-process)
    (fset 'start-process
          #'(lambda (&rest args)
             (apply 'emacs-process-start-process args))))
  (unless (fboundp 'emacs-process-make-process)
    (fset 'emacs-process-make-process
          #'(lambda (&rest plist)
             (apply 'emacs-process--fallback-make-process plist))))
  (unless (fboundp 'make-process)
    (fset 'make-process
          #'(lambda (&rest plist)
             (apply 'emacs-process-make-process plist))))
  (unless (fboundp 'emacs-process-processp)
    (fset 'emacs-process-processp
          #'(lambda (object)
             (emacs-process--fallback-process-p object))))
  (unless (fboundp 'processp)
    (fset 'processp
          #'(lambda (object)
             (emacs-process-processp object))))
  (unless (fboundp 'emacs-process-process-list)
    (fset 'emacs-process-process-list
          #'(lambda ()
             (let ((items emacs-process--fallback-processes)
                   (result nil))
               (while items
                 (if (aref (car items) 8)
                     nil
                   (setq result (cons (car items) result)))
                 (setq items (cdr items)))
               result))))
  (unless (fboundp 'process-list)
    (fset 'process-list
          #'(lambda ()
             (emacs-process-process-list))))
  (unless (fboundp 'emacs-process-process-status)
    (fset 'emacs-process-process-status
          #'(lambda (process)
             (if (emacs-process--fallback-process-p process)
                 (aref process 4)
               nil))))
  (unless (fboundp 'process-status)
    (fset 'process-status
          #'(lambda (process)
             (emacs-process-process-status process))))
  (unless (fboundp 'emacs-process-process-exit-status)
    (fset 'emacs-process-process-exit-status
          #'(lambda (process)
             (if (emacs-process--fallback-process-p process)
                 (or (aref process 5) 0)
               0))))
  (unless (fboundp 'process-exit-status)
    (fset 'process-exit-status
          #'(lambda (process)
             (emacs-process-process-exit-status process))))
  (unless (fboundp 'emacs-process-process-buffer)
    (fset 'emacs-process-process-buffer
          #'(lambda (process)
             (if (emacs-process--fallback-process-p process)
                 (aref process 2)
               nil))))
  (unless (fboundp 'process-buffer)
    (fset 'process-buffer
          #'(lambda (process)
             (emacs-process-process-buffer process))))
  (unless (fboundp 'emacs-process-process-name)
    (fset 'emacs-process-process-name
          #'(lambda (process)
             (if (emacs-process--fallback-process-p process)
                 (aref process 1)
               ""))))
  (unless (fboundp 'process-name)
    (fset 'process-name
          #'(lambda (process)
             (emacs-process-process-name process))))
  (unless (fboundp 'emacs-process-process-command)
    (fset 'emacs-process-process-command
          #'(lambda (process)
             (if (emacs-process--fallback-process-p process)
                 (aref process 3)
               nil))))
  (unless (fboundp 'process-command)
    (fset 'process-command
          #'(lambda (process)
             (emacs-process-process-command process))))
  (unless (fboundp 'emacs-process-process-id)
    (fset 'emacs-process-process-id
          #'(lambda (process)
             (if (emacs-process--fallback-process-p process)
                 (aref process 9)
               nil))))
  (unless (fboundp 'process-id)
    (fset 'process-id
          #'(lambda (process)
             (emacs-process-process-id process))))
  (unless (fboundp 'emacs-process-process-mark)
    (fset 'emacs-process-process-mark
          #'(lambda (process)
             nil)))
  (unless (fboundp 'process-mark)
    (fset 'process-mark
          #'(lambda (process)
             (emacs-process-process-mark process))))
  (unless (fboundp 'emacs-process-set-process-filter)
    (fset 'emacs-process-set-process-filter
          #'(lambda (process filter)
             (if (emacs-process--fallback-process-p process)
                 (progn
                   (aset process 6 filter)
                   filter)
               nil))))
  (unless (fboundp 'set-process-filter)
    (fset 'set-process-filter
          #'(lambda (process filter)
             (emacs-process-set-process-filter process filter))))
  (unless (fboundp 'emacs-process-set-process-sentinel)
    (fset 'emacs-process-set-process-sentinel
          #'(lambda (process sentinel)
             (if (emacs-process--fallback-process-p process)
                 (progn
                   (aset process 7 sentinel)
                   sentinel)
               nil))))
  (unless (fboundp 'set-process-sentinel)
    (fset 'set-process-sentinel
          #'(lambda (process sentinel)
             (emacs-process-set-process-sentinel process sentinel))))
  (unless (fboundp 'emacs-process-accept-process-output)
    (fset 'emacs-process-accept-process-output
          #'(lambda (&optional process seconds millisec just-this-one)
             nil)))
  (unless (fboundp 'accept-process-output)
    (fset 'accept-process-output
          #'(lambda (&optional process seconds millisec just-this-one)
             (emacs-process-accept-process-output
              process seconds millisec just-this-one))))
  (unless (fboundp 'emacs-process-signal-process)
    (fset 'emacs-process-signal-process
          #'(lambda (process-or-pid signum)
             (if (emacs-process--fallback-process-p process-or-pid)
                 (progn
                   (aset process-or-pid 4 'signal)
                   (aset process-or-pid 5 1)
                   process-or-pid)
               nil))))
  (unless (fboundp 'signal-process)
    (fset 'signal-process
          #'(lambda (process-or-pid signum)
             (emacs-process-signal-process process-or-pid signum))))
  (unless (fboundp 'emacs-process-kill-process)
    (fset 'emacs-process-kill-process
          #'(lambda (process)
             (signal-process process 'KILL))))
  (unless (fboundp 'kill-process)
    (fset 'kill-process
          #'(lambda (process)
             (emacs-process-kill-process process))))
  (unless (fboundp 'emacs-process-process-send-string)
    (fset 'emacs-process-process-send-string
          #'(lambda (process string)
             nil)))
  (unless (fboundp 'process-send-string)
    (fset 'process-send-string
          #'(lambda (process string)
             (emacs-process-process-send-string process string))))
  (unless (fboundp 'emacs-process-process-send-eof)
    (fset 'emacs-process-process-send-eof
          #'(lambda (&optional process)
             nil)))
  (unless (fboundp 'process-send-eof)
    (fset 'process-send-eof
          #'(lambda (&optional process)
             (emacs-process-process-send-eof process))))
  (unless (fboundp 'emacs-process-delete-process)
    (fset 'emacs-process-delete-process
          #'(lambda (process)
             (if (emacs-process--fallback-process-p process)
                 (progn
                   (aset process 8 t)
                   process)
               nil))))
  (unless (fboundp 'delete-process)
    (fset 'delete-process
          #'(lambda (process)
             (emacs-process-delete-process process))))
  (unless (fboundp 'emacs-process-shell-command)
    (fset 'emacs-process-shell-command
          #'(lambda (command &optional output-buffer error-buffer)
             (call-process emacs-process-shell-file-name
                           nil
                           (if output-buffer output-buffer t)
                           nil
                           emacs-process-shell-command-switch
                           command))))
  (unless (fboundp 'shell-command)
    (fset 'shell-command
          #'(lambda (command &optional output-buffer error-buffer)
             (emacs-process-shell-command
              command output-buffer error-buffer))))
  (unless (fboundp 'emacs-process-shell-command-on-region)
    (fset 'emacs-process-shell-command-on-region
          #'(lambda (start end command &optional output-buffer replace-flag
                          error-buffer display-error-buffer
                          region-noncontiguous-p)
             (let ((destination
                    (if replace-flag
                        emacs-process-shell-command-on-region-output-file
                      (if output-buffer
                          output-buffer
                        emacs-process-shell-command-on-region-output-file)))
                   (status 1))
               (when (fboundp 'nl-write-file)
                 (nl-write-file destination ""))
               (setq status
                     (call-process-region
                      start end emacs-process-shell-file-name
                      nil destination nil
                      emacs-process-shell-command-switch command))
               (when (and replace-flag
                          (fboundp 'delete-region)
                          (fboundp 'insert))
                 (let ((text (if (fboundp 'rdf) (rdf destination) "")))
                   (delete-region start end)
                   (insert text)))
               status))))
  (unless (fboundp 'shell-command-on-region)
    (fset 'shell-command-on-region
          #'(lambda (start end command &optional output-buffer replace-flag
                          error-buffer display-error-buffer
                          region-noncontiguous-p)
             (emacs-process-shell-command-on-region
              start end command output-buffer replace-flag error-buffer
              display-error-buffer region-noncontiguous-p))))
  (unless (fboundp 'emacs-process-async-shell-command)
    (fset 'emacs-process-async-shell-command
          #'(lambda (command &optional output-buffer error-buffer)
             (make-process
              :name (concat "async-shell-command<" command ">")
              :buffer (or output-buffer "*Async Shell Command*")
              :command (list emacs-process-shell-file-name
                             emacs-process-shell-command-switch
                             command)))))
  (unless (fboundp 'async-shell-command)
    (fset 'async-shell-command
          #'(lambda (command &optional output-buffer error-buffer)
             (emacs-process-async-shell-command
              command output-buffer error-buffer))))
  (unless (fboundp 'emacs-process-shell-command-to-string)
    (fset 'emacs-process-shell-command-to-string
          #'(lambda (command)
             (if (fboundp 'with-temp-buffer)
                 (with-temp-buffer
                   (call-process emacs-process-shell-file-name
                                 nil t nil
                                 emacs-process-shell-command-switch
                                 command)
                   (buffer-string))
               ""))))
  (unless (fboundp 'shell-command-to-string)
    (fset 'shell-command-to-string
          #'(lambda (command)
             (emacs-process-shell-command-to-string command))))
  (provide 'emacs-process)
  (provide 'emacs-process-builtins)
  t)

(defvar nemacs-runtime-image-preload--force-install nil
  "Non-nil while a standalone bake force-installs the frame/tab cells (treats them as unbound).")

(defun nemacs-runtime-image-preload--install-frame-core ()
  "Install the minimal frame daily-driver surface without source `load'."
  (unless (boundp 'emacs-frame--runtime-id-counter)
    (defvar emacs-frame--runtime-id-counter 0))
  (unless (boundp 'emacs-frame--runtime-registry)
    (defvar emacs-frame--runtime-registry nil))
  (unless (boundp 'emacs-frame--runtime-selected-frame)
    (defvar emacs-frame--runtime-selected-frame nil))
  (unless (and (not nemacs-runtime-image-preload--force-install) (fboundp 'emacs-frame--runtime-cell))
    (defun emacs-frame--runtime-cell (frame key)
      "Return FRAME's cell for KEY."
      (assq key frame)))
  (unless (and (not nemacs-runtime-image-preload--force-install) (fboundp 'emacs-frame--runtime-ref))
    (defun emacs-frame--runtime-ref (frame key)
      "Return FRAME's value for KEY."
      (cdr (assq key frame))))
  (unless (and (not nemacs-runtime-image-preload--force-install) (fboundp 'emacs-frame--runtime-set))
    (fset 'emacs-frame--runtime-set
          #'(lambda (frame key value)
             (let ((cell (emacs-frame--runtime-cell frame key)))
               (if cell
                   (setcdr cell value)
                 (setq frame (cons (cons key value) frame)))
               value))))
  (unless (and (not nemacs-runtime-image-preload--force-install) (fboundp 'emacs-frame--runtime-frame-object-p))
    (fset 'emacs-frame--runtime-frame-object-p
          #'(lambda (object)
             (and (consp object)
                  (assq 'nemacs-frame object)))))
  (unless (and (not nemacs-runtime-image-preload--force-install) (fboundp 'emacs-frame--runtime-live-p))
    (defun emacs-frame--runtime-live-p (object)
      "Return non-nil when OBJECT is a registered frame not marked dead."
      (and (memq object emacs-frame--runtime-registry)
           (not (cdr (assq 'dead object)))))
    (nemacs-runtime-defer-byte-compile '(emacs-frame--runtime-live-p)))
  (unless (and (not nemacs-runtime-image-preload--force-install) (fboundp 'emacs-frame--runtime-make-frame-object))
    (fset 'emacs-frame--runtime-make-frame-object
          #'(lambda (&optional parameters)
             (setq emacs-frame--runtime-id-counter
                   (+ emacs-frame--runtime-id-counter 1))
             (let* ((id emacs-frame--runtime-id-counter)
                    (frame (list (cons 'nemacs-frame t)
                                 (cons 'id id)
                                 (cons 'backend 'stub)
                                 (cons 'name (concat "F" (number-to-string id)))
                                 (cons 'width 80)
                                 (cons 'height (if noninteractive 25 24))
                                 (cons 'pixel-width 640)
                                 (cons 'pixel-height 384)
                                 (cons 'left 0)
                                 (cons 'top 0)
                                 (cons 'visible t)
                                 ;; GNU's terminal frame reports the terminal's colors.
                                 (cons 'parameters
                                       (list (cons 'tab-bar-lines 0)
                                             (cons 'foreground-color "unspecified-fg")
                                             (cons 'background-color "unspecified-bg")
                                             (cons 'background-mode 'dark)))
                                 (cons 'dead nil))))
               (when parameters
                 (emacs-frame--runtime-apply-parameters frame parameters))
               frame))))
  (unless (and (not nemacs-runtime-image-preload--force-install) (fboundp 'emacs-frame--runtime-ensure-initial))
    (fset 'emacs-frame--runtime-ensure-initial
          #'(lambda ()
             (unless (emacs-frame--runtime-live-p
                      emacs-frame--runtime-selected-frame)
               (let ((frame (emacs-frame--runtime-make-frame-object nil)))
                 (setq emacs-frame--runtime-registry (list frame))
                 (setq emacs-frame--runtime-selected-frame frame)))
             emacs-frame--runtime-selected-frame)))
  (unless (and (not nemacs-runtime-image-preload--force-install) (fboundp 'emacs-frame--runtime-get))
    (fset 'emacs-frame--runtime-get
          #'(lambda (&optional frame)
             (let ((target (if frame
                               frame
                             (emacs-frame--runtime-ensure-initial))))
               (unless (emacs-frame--runtime-live-p target)
                 (signal 'wrong-type-argument (list 'frame-live-p target)))
               target))))
  (unless (and (not nemacs-runtime-image-preload--force-install) (fboundp 'emacs-frame--runtime-put-parameter))
    (fset 'emacs-frame--runtime-put-parameter
          #'(lambda (frame key value)
             (let* ((pcell (emacs-frame--runtime-cell frame 'parameters))
                    (plist (cdr pcell))
                    (existing (assq key plist)))
               (if existing
                   (setcdr existing value)
                 (setcdr pcell (cons (cons key value) plist)))
               value))))
  (unless (and (not nemacs-runtime-image-preload--force-install) (fboundp 'emacs-frame--runtime-apply-parameters))
    (fset 'emacs-frame--runtime-apply-parameters
          #'(lambda (frame parameters)
             (dolist (pair parameters)
               (let ((key (car pair))
                     (value (cdr pair)))
                 (cond
                  ((eq key 'width)
                   (emacs-frame--runtime-set frame 'width value)
                   (emacs-frame--runtime-set frame 'pixel-width (* value 8)))
                  ((eq key 'height)
                   (emacs-frame--runtime-set frame 'height value)
                   (emacs-frame--runtime-set frame 'pixel-height (* value 16)))
                  ((eq key 'left)
                   (emacs-frame--runtime-set frame 'left value))
                  ((eq key 'top)
                   (emacs-frame--runtime-set frame 'top value))
                  ((eq key 'name)
                   (emacs-frame--runtime-set frame 'name value))
                  ((eq key 'visibility)
                   (emacs-frame--runtime-set frame 'visible value)))
                 (emacs-frame--runtime-put-parameter frame key value)))
             frame)))
  (unless (and (not nemacs-runtime-image-preload--force-install) (fboundp 'emacs-frame-reset))
    (fset 'emacs-frame-reset
          #'(lambda ()
             (setq emacs-frame--runtime-id-counter 0)
             (setq emacs-frame--runtime-registry nil)
             (setq emacs-frame--runtime-selected-frame nil)
             nil)))
  (unless (and (not nemacs-runtime-image-preload--force-install) (fboundp 'framep))
    (fset 'framep
          #'(lambda (object)
             (and (emacs-frame--runtime-frame-object-p object)
                  (emacs-frame--runtime-ref object 'backend)))))
  (unless (and (not nemacs-runtime-image-preload--force-install) (fboundp 'frame-live-p))
    (fset 'frame-live-p
          #'(lambda (object)
             (and (emacs-frame--runtime-live-p object)
                  (emacs-frame--runtime-ref object 'backend)))))
  (unless (and (not nemacs-runtime-image-preload--force-install) (fboundp 'selected-frame))
    (fset 'selected-frame
          #'(lambda ()
             (emacs-frame--runtime-ensure-initial))))
  (unless (and (not nemacs-runtime-image-preload--force-install) (fboundp 'frame-list))
    (fset 'frame-list
          #'(lambda ()
             (emacs-frame--runtime-ensure-initial)
             (let ((live nil))
               (dolist (frame emacs-frame--runtime-registry)
                 (when (emacs-frame--runtime-live-p frame)
                   (setq live (append live (list frame)))))
               live))))
  (unless (and (not nemacs-runtime-image-preload--force-install) (fboundp 'make-frame))
    (fset 'make-frame
          #'(lambda (&optional parameters)
             (emacs-frame--runtime-ensure-initial)
             (let ((frame
                    (emacs-frame--runtime-make-frame-object parameters)))
               (setq emacs-frame--runtime-registry
                     (append emacs-frame--runtime-registry (list frame)))
               frame))))
  (unless (and (not nemacs-runtime-image-preload--force-install) (fboundp 'delete-frame))
    (fset 'delete-frame
          #'(lambda (&optional frame force)
             ;; Deleting a dead frame does nothing, as in GNU.
             (unless (and frame (emacs-frame--runtime-frame-object-p frame)
                          (cdr (assq 'dead frame)))
               (let ((target (emacs-frame--runtime-get frame)))
                 (when (<= (length (frame-list)) 1)
                   (error "Attempt to delete the sole visible or iconified frame"))
                 (emacs-frame--runtime-set target 'dead t)
                 (when (eq target emacs-frame--runtime-selected-frame)
                   (setq emacs-frame--runtime-selected-frame
                         (car (frame-list))))
                 nil)))))
  (unless (and (not nemacs-runtime-image-preload--force-install) (fboundp 'delete-other-frames))
    (fset 'delete-other-frames
          #'(lambda (&optional frame)
             (let ((keep (emacs-frame--runtime-get frame)))
               (dolist (candidate (frame-list))
                 (unless (eq candidate keep)
                   (delete-frame candidate)))
               nil))))
  (unless (and (not nemacs-runtime-image-preload--force-install) (fboundp 'window-frame))
    (fset 'window-frame
          #'(lambda (&optional window)
             (cond
              ((framep window) window)
              ((and window (not (windowp window)))
               (signal 'wrong-type-argument (list 'window-valid-p window)))
              (t (selected-frame))))))
  (unless (and (not nemacs-runtime-image-preload--force-install) (fboundp 'frame-width))
    (fset 'frame-width
          #'(lambda (&optional frame)
             (emacs-frame--runtime-ref
              (emacs-frame--runtime-get frame) 'width))))
  (unless (and (not nemacs-runtime-image-preload--force-install) (fboundp 'frame-height))
    (fset 'frame-height
          #'(lambda (&optional frame)
             (emacs-frame--runtime-ref
              (emacs-frame--runtime-get frame) 'height))))
  (unless (and (not nemacs-runtime-image-preload--force-install) (fboundp 'frame-char-width))
    (fset 'frame-char-width
          #'(lambda (&optional frame)
             (if (and frame (not (framep frame)))
                 (signal 'wrong-type-argument (list 'framep frame))
               (if window-system 8 1)))))
  (unless (and (not nemacs-runtime-image-preload--force-install) (fboundp 'frame-char-height))
    (fset 'frame-char-height
          #'(lambda (&optional frame)
             (if (and frame (not (framep frame)))
                 (signal 'wrong-type-argument (list 'framep frame))
               (if window-system 16 1)))))
  (unless (and (not nemacs-runtime-image-preload--force-install) (fboundp 'frame-pixel-width))
    (fset 'frame-pixel-width
          #'(lambda (&optional frame)
             (emacs-frame--runtime-ref
              (emacs-frame--runtime-get frame) 'pixel-width))))
  (unless (and (not nemacs-runtime-image-preload--force-install) (fboundp 'frame-pixel-height))
    (fset 'frame-pixel-height
          #'(lambda (&optional frame)
             (emacs-frame--runtime-ref
              (emacs-frame--runtime-get frame) 'pixel-height))))
  (unless (and (not nemacs-runtime-image-preload--force-install) (fboundp 'set-frame-size))
    (fset 'set-frame-size
          #'(lambda (frame cols lines &optional pixelwise)
             (let ((target (emacs-frame--runtime-get frame)))
               (unless (integerp cols) (signal 'wrong-type-argument (list 'integerp cols)))
               (unless (integerp lines) (signal 'wrong-type-argument (list 'integerp lines)))
               (emacs-frame--runtime-set target 'width cols)
               (emacs-frame--runtime-set target 'height lines)
               (emacs-frame--runtime-set target 'pixel-width (* cols 8))
               (emacs-frame--runtime-set target 'pixel-height (* lines 16))
               nil))))
  (unless (and (not nemacs-runtime-image-preload--force-install) (fboundp 'set-frame-position))
    (fset 'set-frame-position
          #'(lambda (frame x y)
             (let ((target (emacs-frame--runtime-get frame)))
               (unless (integerp x) (signal 'wrong-type-argument (list 'integerp x)))
               (unless (integerp y) (signal 'wrong-type-argument (list 'integerp y)))
               (emacs-frame--runtime-set target 'left x)
               (emacs-frame--runtime-set target 'top y)
               nil))))
  (unless (and (not nemacs-runtime-image-preload--force-install) (fboundp 'frame-parameters))
    (fset 'frame-parameters
          #'(lambda (&optional frame)
             (when (and frame (not (framep frame)))
               (signal 'wrong-type-argument (list 'framep frame)))
             (let ((target (emacs-frame--runtime-get frame)))
               (append
                (list (cons 'width (emacs-frame--runtime-ref target 'width))
                      (cons 'height (emacs-frame--runtime-ref target 'height))
                      (cons 'left (emacs-frame--runtime-ref target 'left))
                      (cons 'top (emacs-frame--runtime-ref target 'top))
                      (cons 'name (emacs-frame--runtime-ref target 'name))
                      (cons 'visibility
                            (emacs-frame--runtime-ref target 'visible)))
                (emacs-frame--runtime-ref target 'parameters))))))
  (unless (and (not nemacs-runtime-image-preload--force-install) (fboundp 'frame-parameter))
    (fset 'frame-parameter
          (if (fboundp 'emacs-frame--runtime-frame-parameter)
              #'emacs-frame--runtime-frame-parameter
            #'(lambda (frame parameter)
               (unless (symbolp parameter)
                 (signal 'wrong-type-argument (list 'symbolp parameter)))
               (cdr (assq parameter (frame-parameters frame)))))))
  (unless (and (not nemacs-runtime-image-preload--force-install) (fboundp 'set-frame-parameter))
    (fset 'set-frame-parameter
          #'(lambda (frame parameter value)
             (emacs-frame--runtime-apply-parameters
              (emacs-frame--runtime-get frame)
              (list (cons parameter value)))
             value)))
  (unless (and (not nemacs-runtime-image-preload--force-install) (fboundp 'modify-frame-parameters))
    (fset 'modify-frame-parameters
          #'(lambda (frame alist)
             (emacs-frame--runtime-apply-parameters
              (emacs-frame--runtime-get frame) alist)
             nil)))
  (unless (and (not nemacs-runtime-image-preload--force-install) (fboundp 'frame-visible-p))
    (if (fboundp 'emacs-frame--runtime-frame-visible-p)
        (fset 'frame-visible-p #'emacs-frame--runtime-frame-visible-p)
      (fset 'frame-visible-p
            #'(lambda (frame)
               (emacs-frame--runtime-ref
                (emacs-frame--runtime-get frame) 'visible)))))
  (unless (and (not nemacs-runtime-image-preload--force-install) (fboundp 'make-frame-visible))
    (fset 'make-frame-visible
          #'(lambda (&optional frame)
             (let ((target (emacs-frame--runtime-get frame)))
               (emacs-frame--runtime-set target 'visible t)
               target))))
  (unless (and (not nemacs-runtime-image-preload--force-install) (fboundp 'make-frame-invisible))
    (fset 'make-frame-invisible
          #'(lambda (&optional frame force)
             (let ((target (emacs-frame--runtime-get frame)))
               (unless (or force (< 1 (length (frame-list))))
                 (error "Attempt to make invisible the sole visible or iconified frame"))
               (emacs-frame--runtime-set target 'visible nil)
               nil))))
  (unless (and (not nemacs-runtime-image-preload--force-install) (fboundp 'raise-frame))
    (fset 'raise-frame
          #'(lambda (&optional frame)
             (interactive "")
             (emacs-frame--runtime-get frame)
             nil)))
  (unless (and (not nemacs-runtime-image-preload--force-install) (fboundp 'lower-frame))
    (fset 'lower-frame
          #'(lambda (&optional frame)
             (interactive "")
             (emacs-frame--runtime-get frame)
             nil)))
  (unless (and (not nemacs-runtime-image-preload--force-install) (fboundp 'select-frame))
    (fset 'select-frame
          #'(lambda (frame &optional norecord)
             (unless (emacs-frame--runtime-live-p frame)
               (signal 'wrong-type-argument (list 'frame-live-p frame)))
             (setq emacs-frame--runtime-selected-frame frame))))
  (unless (and (not nemacs-runtime-image-preload--force-install) (fboundp 'frame-focus))
    (fset 'frame-focus
          #'(lambda (&optional frame)
             ;; There is no focus redirection.
             (emacs-frame--runtime-get frame)
             nil)))
  (unless (and (not nemacs-runtime-image-preload--force-install) (fboundp 'frame-windows))
    (fset 'frame-windows '(lambda (&optional frame) nil)))
  (unless (and (not nemacs-runtime-image-preload--force-install) (fboundp 'display-pixel-width))
    (fset 'display-pixel-width '(lambda (&optional display) 1024)))
  (unless (and (not nemacs-runtime-image-preload--force-install) (fboundp 'display-pixel-height))
    (fset 'display-pixel-height '(lambda (&optional display) 768)))
  (provide 'frame)
  (provide 'emacs-frame-builtins)
  t)

(defun nemacs-runtime-image-preload--install-tab-core ()
  "Install the tab-bar height primitive."
  (unless (and (not nemacs-runtime-image-preload--force-install) (fboundp 'tab-bar-height))
    (fset 'tab-bar-height
          #'(lambda (&optional frame pixelwise)
             (if (bound-and-true-p tab-bar-mode)
                 (if pixelwise (frame-char-height frame) 1)
               0))))
  t)

(defun nemacs-runtime-image-preload--install-subr-x-core ()
  "Install common `subr-x' support helpers without source `load'."
  (unless (featurep 'subr-x)
    (unless (and (not nemacs-runtime-image-preload--force-install) (fboundp 'internal--thread-argument))
      (defmacro internal--thread-argument (first &rest forms)
        (let ((value (car forms))
              (tail (cdr forms)))
          (while tail
            (let ((form (car tail)))
              (setq value
                    (cond
                     ((consp form)
                      (if first
                          (cons (car form) (cons value (cdr form)))
                        (append form (list value))))
                     (first (list form value))
                     (t (list form value)))))
            (setq tail (cdr tail)))
          value)))
    (unless (and (not nemacs-runtime-image-preload--force-install) (fboundp 'thread-first))
      (defmacro thread-first (&rest forms)
        (declare (indent 0))
        (cons 'internal--thread-argument (cons t forms))))
    (unless (and (not nemacs-runtime-image-preload--force-install) (fboundp 'thread-last))
      (defmacro thread-last (&rest forms)
        (declare (indent 0))
        (cons 'internal--thread-argument (cons nil forms))))
    (unless (and (not nemacs-runtime-image-preload--force-install) (fboundp 'hash-table-empty-p))
      (fset 'hash-table-empty-p (lambda (hash-table)
                                  (= (hash-table-count hash-table) 0))))
    (unless (and (not nemacs-runtime-image-preload--force-install) (fboundp 'hash-table-keys))
      (fset 'hash-table-keys
            (lambda (hash-table)
              (let (keys)
                (maphash (lambda (key _value) (push key keys)) hash-table)
                keys))))
    (unless (and (not nemacs-runtime-image-preload--force-install) (fboundp 'hash-table-values))
      (fset 'hash-table-values
            (lambda (hash-table)
              (let (values)
                (maphash (lambda (_key value) (push value values)) hash-table)
                values))))
    (unless (and (not nemacs-runtime-image-preload--force-install) (fboundp 'string-remove-prefix))
      (fset 'string-remove-prefix
            (lambda (prefix string)
              (if (string-prefix-p prefix string)
                  (substring string (length prefix))
                string))))
    (unless (and (not nemacs-runtime-image-preload--force-install) (fboundp 'string-remove-suffix))
      (fset 'string-remove-suffix
            (lambda (suffix string)
              (if (string-suffix-p suffix string)
                  (substring string 0 (- (length string) (length suffix)))
                string))))
    (unless (and (not nemacs-runtime-image-preload--force-install) (fboundp 'string-replace))
      (fset 'string-replace
            (lambda (from-string to-string in-string)
              (if (= (length from-string) 0)
                  in-string
                (let ((start 0)
                      pieces
                      pos)
                  (while (setq pos (string-search from-string in-string start))
                    (push (substring in-string start pos) pieces)
                    (push to-string pieces)
                    (setq start (+ pos (length from-string))))
                  (push (substring in-string start) pieces)
                  (apply #'concat (nreverse pieces)))))))
    (unless (and (not nemacs-runtime-image-preload--force-install) (fboundp 'string-limit))
      (fset 'string-limit
            (lambda (string length &optional end _coding-system)
              (cond
               ((<= (length string) length) string)
               (end (substring string (- (length string) length)))
               (t (substring string 0 length))))))
    (unless (and (not nemacs-runtime-image-preload--force-install) (fboundp 'string-pad))
      (fset 'string-pad
            (lambda (string length &optional padding start)
              (let ((pad-length (- length (length string))))
                (if (<= pad-length 0)
                    string
                  (let ((pad (make-string pad-length (or padding ?\s))))
                    (if start (concat pad string) (concat string pad))))))))
    (unless (and (not nemacs-runtime-image-preload--force-install) (fboundp 'proper-list-p))
      (fset 'proper-list-p
            (lambda (object)
              (let ((tail object)
                    (len 0))
                (while (consp tail)
                  (setq len (1+ len)
                        tail (cdr tail)))
                (and (null tail) len)))))
    (unless (and (not nemacs-runtime-image-preload--force-install) (fboundp 'mapcan))
      (fset 'mapcan
            (lambda (function sequence &rest more-sequences)
              (apply #'nconc (apply #'mapcar function sequence more-sequences)))))
    (provide 'subr-x))
  t)

(defun nemacs-runtime-image-preload--install-support-core ()
  "Install lightweight support facades without source load."
  (nemacs-runtime-image-preload--install-subr-x-core)
  (require 'seq)
  (require 'map)
  (unless (featurep 'emacs-symbol)
    (require 'emacs-symbol))
  (require 'case-table)
  t)

;; Source-v1 runtime images replay top-level `setq' / `fset' reliably, while
;; helper `defun' forms are not a dependable runtime surface.  In standalone
;; bakes, force the frame/tab installers past earlier stub `fboundp' results so
;; the GUI-neutral API cells are recorded in the base image.  Host Emacs keeps
;; its native frame/tab functions because `nelisp--write-stdout-bytes' is not
;; present there.
(defun nemacs-runtime-image-preload--force-install-frame-tab-core ()
  "Force-install frame/tab API cells for standalone runtime-image bakes."
  ;; Do not fset `fboundp' here: restoring it from `symbol-function' stores the legacy
  ;; (builtin fboundp) list in the cell, which replaces the Subr object and sends every
  ;; compiled `fboundp' call through the slow generic call path.
  (setq nemacs-runtime-image-preload--force-install t)
  (nemacs-runtime-image-preload--install-frame-core)
  (nemacs-runtime-image-preload--install-tab-core)
  (setq nemacs-runtime-image-preload--force-install nil)
  t)

(when (fboundp 'nelisp--write-stdout-bytes)
  (nemacs-runtime-image-preload--force-install-frame-tab-core))

;; Task #17 (M1) — Magit bridge extension.  Mirrors
;; `nemacs-runtime-image-preload-vendor-core-extension' above: a thin
;; dispatcher that hands off to the real logic owned by
;; `packages/emacs-lib-bridges/src/nelisp-emacs-magit-bridge.el' (per CLAUDE.md/AGENTS.md, session/image
;; wiring stays thin; the reusable "bring the real vendor Magit chain into a
;; NeLisp session" behavior belongs in a `src/' module, not here).
(defun nemacs-runtime-image-preload-magit-extension (repo-root)
  "Extend an already-baked base runtime image with the real vendor Magit chain.
REPO-ROOT is the repository root (matches the other preload entry points'
REPO-ROOT convention); the Magit bridge bundle and its own preconditions
are resolved relative to it."
  (nemacs-runtime-image-preload--load-source-file
   (expand-file-name "packages/emacs-lib-bridges/src/nelisp-emacs-magit-bridge.el" repo-root))
  (setq nelisp-emacs-magit-bridge-repo-root repo-root)
  (nelisp-emacs-magit-bridge-load)
  t)

(provide 'nemacs-runtime-image-preload)

;;; nemacs-runtime-image-preload.el ends here
