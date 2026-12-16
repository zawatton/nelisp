;;; nemacs-main-test.el --- ERT for nemacs-main runner  -*- lexical-binding: t; -*-

;;; Commentary:

;; Track N ERT.  Verifies the runner's option parsing, batch entry,
;; TUI realise/shutdown lifecycle, initial-paint tolerance, event
;; loop quit-flag handling, and the bin/nemacs shell wrapper's
;; surface (= --version / --print-paths / --batch).

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'nemacs-main)
(require 'emacs-tui-event)

;;;; --- fixtures ------------------------------------------------------

(defmacro nemacs-main-test--with-options (plist &rest body)
  "Bind `nemacs-main-options' to PLIST around BODY."
  (declare (indent 1) (debug (form body)))
  `(let ((nemacs-main-options ,plist))
     ,@body))

(defmacro nemacs-main-test--fresh-runner (&rest body)
  "Reset all runner state vars around BODY."
  (declare (indent 0) (debug (body)))
  `(let ((nemacs-main--backend nil)
         (nemacs-main--frame nil)
         (nemacs-main--redisplay nil)
         (nemacs-main--event-handle nil)
         (nemacs-main--tui-features-loaded-p nil)
         (nemacs-main--tui-state-prepared-p nil)
         (nemacs-main--tui-heap-prepared-p nil)
         (nemacs-main--quit-flag nil))
     ,@body))

;;;; A. Load + parity

(ert-deftest nemacs-main-test/feature-loaded ()
  (should (featurep 'nemacs-main))
  (dolist (sym '(nemacs-main nemacs-batch-main
                 nemacs-main-option nemacs-main-status-banner
                 nemacs-main--realise-tui nemacs-main--shutdown-tui
                 nemacs-main--initial-paint nemacs-main--event-loop
                 nemacs-main--event-loop-tick nemacs-main--repaint-tui
                 nemacs-main--drain-input-burst
                 nemacs-main--rebuild-single-key-cache
                 nemacs-main--dispatch-key-code
                 nemacs-main--dispatch-printable-self-insert-direct
                 nemacs-main--sync-selected-window-buffer
                 nemacs-main--insert-repaint-hint-p
                 nemacs-main-switch-to-buffer-interactive
                 nemacs-main-list-buffers-interactive
                 nemacs-main-kill-buffer-interactive
                 nemacs-main-execute-extended-command
                 nemacs-main--standalone-batch-p
                 nemacs-main--startup nemacs-main--quit
                 nemacs-main--startup-arguments))
    (should (fboundp sym))))

;;;; B. nemacs-main-option

(ert-deftest nemacs-main-test/xcb-startup-preserves-native-buffer-selection ()
  "A startup function's selected buffer wins over the unused pure scratch."
  (let ((nemacs-initialized t)
        (nemacs-main-options '(:frontend xcb))
        (emacs-window--root nil)
        (emacs-window--selected nil)
        (nelisp-ec--current-buffer nil)
        (nelisp-ec--buffers nil)
        (native (generate-new-buffer " *xcb-startup*")))
    (unwind-protect
        (progn
          (nelisp-ec-set-buffer (nelisp-ec-generate-new-buffer "*scratch*"))
          (cl-letf (((symbol-function 'nemacs-main--startup)
                     (lambda (&optional _batch-p)
                       (emacs-window-set-window-buffer
                        (emacs-window-selected-window) native)))
                    ((symbol-function 'nemacs-main--init-keymap) #'ignore)
                    ((symbol-function 'require) (lambda (&rest _) t))
                    ((symbol-function 'nelisp-gui-frontend-run)
                     (lambda ()
                       (should (eq (emacs-window-window-buffer
                                    (emacs-window-selected-window)) native)))))
            (nemacs-main)))
      (kill-buffer native))))

(ert-deftest nemacs-main-test/option-returns-default ()
  (nemacs-main-test--with-options nil
    (should (null (nemacs-main-option :batch)))
    (should (eq 'fallback
                (nemacs-main-option :missing 'fallback)))))

(ert-deftest nemacs-main-test/option-returns-set-value ()
  (nemacs-main-test--with-options '(:batch t :driver host)
    (should (eq t (nemacs-main-option :batch)))
    (should (eq 'host (nemacs-main-option :driver)))
    (should (null (nemacs-main-option :load)))))

(ert-deftest nemacs-main-test/unbound-unicode-single-key-self-inserts ()
  "Plain Unicode scalar keys use the default insert command only if unbound."
  (let ((nemacs-main--global-keymap 'test-map)
        (nemacs-main--single-key-cache nil)
        (nemacs-main--single-key-cache-map nil))
    (cl-letf (((symbol-function 'nemacs-main--lookup-key-vec)
               (lambda (key)
                 (pcase (aref key 0)
                   (#x65e5 'explicit-command)
                   (#x732B 'prefix-map)
                   (_ nil)))))
      (should (eq 'self-insert-command
                  (nemacs-main--lookup-single-key #x3042)))
      (should (eq 'explicit-command
                  (nemacs-main--lookup-single-key #x65e5)))
      (should (eq 'prefix-map
                  (nemacs-main--lookup-single-key #x732B)))
      (should-not (nemacs-main--lookup-single-key #x0085))
      (should-not (nemacs-main--lookup-single-key #xd800)))))

(ert-deftest nemacs-main-test/startup-preserves-cli-order ()
  (let ((cli '("--eval" "(message \"before\")" "-l" "file" "-f" "command")))
    (nemacs-main-test--with-options (list :command-line cli :init-file-user nil)
      (should (equal cli (nemacs-main--startup-arguments))))))

(ert-deftest nemacs-main-test/startup-translates-lisp-options ()
  (nemacs-main-test--with-options
      '(:init-file-user nil :inhibit-startup-screen t :load-path ("local")
        :load ("fixture.el") :eval-forms ((+ 1 2)) :funcall (demo) :args ("file"))
    (should (equal (nemacs-main--startup-arguments)
                   '("-q" "--no-splash" "-L" "local" "-l" "fixture.el"
                     "--eval" "(+ 1 2)" "-f" "demo" "file")))))

(ert-deftest nemacs-main-test/xcb-preflight-loads-selected-frontend ()
  "The preflight `require' must see the launcher's frontend directory first."
  (let* ((frontend (make-temp-file "nemacs-frontend" t))
         (nemacs-main-options (list :frontend 'xcb
                                    :frontend-directory frontend))
         (stale "/stale/reader/packages/nelisp-gui-xcb/src")
         (seen nil))
    (unwind-protect
        (cl-letf (((symbol-function 'require)
                   (lambda (feature &rest _)
                     (when (eq feature 'nelisp-gui-xcb)
                       (setq seen (copy-sequence load-path))
                       (throw 'nemacs-main-test--stop nil))
                     t)))
          ;; Absent, and already present behind a stale same-named library.
          (dolist (initial (list (list stale) (list stale frontend)))
            (let ((load-path (copy-sequence initial)))
              (setq seen nil)
              (catch 'nemacs-main-test--stop
                (nemacs-main--prepare-xcb-fringe-face))
              (should (equal frontend (car seen)))
              (should (= 1 (cl-count frontend seen :test #'equal))))))
      (delete-directory frontend))))

(ert-deftest nemacs-main-test/relocate-load-path-onto-home ()
  "Entries inherited from a NeLisp build tree move under the launcher's home."
  (let* ((home (directory-file-name (make-temp-file "nemacs-home" t)))
         (foreign "/stale/build/tree")
         (nested "/stale/build/tree/nested/copy")
         (user "/user/checkout/packages/custom/src")
         (in-home (lambda (rel) (concat home "/" rel))))
    (unwind-protect
        (progn
          (dolist (rel '("packages/emacs-lib-core/src" "packages/ffi/src"
                         "vendor/lisp" "nested/extra"))
            (make-directory (funcall in-home rel) t))
          (let ((load-path (list (funcall in-home "packages/emacs-lib-core/src")
                                 nil
                                 (concat foreign "/packages/ffi/src")
                                 (concat foreign "/vendor/lisp")
                                 (concat foreign "/vendor/only-there")
                                 user
                                 (concat foreign "/packages/emacs-lib-core/src")
                                 (concat foreign "/nested/extra")
                                 (concat nested "/packages/emacs-lib-core/src")
                                 (concat nested "/vendor/lisp")
                                 (funcall in-home "vendor/lisp"))))
            (should (equal (nemacs-main--relocate-load-path home)
                           (list (concat foreign "/vendor/only-there"))))
            ;; nil and the user's own checkout stay; the nested tree maps by
            ;; its own root, not as a subdirectory of the containing one.
            (should (equal load-path
                           (list (funcall in-home "packages/emacs-lib-core/src")
                                 nil
                                 (funcall in-home "packages/ffi/src")
                                 (funcall in-home "vendor/lisp")
                                 user
                                 (funcall in-home "nested/extra")
                                 (funcall in-home "vendor/lisp")))))
          ;; Without a home, or when everything is already under it, nothing
          ;; changes.
          (let ((load-path (list (concat foreign "/packages/emacs-lib-core/src"))))
            (should-not (nemacs-main--relocate-load-path nil))
            (should (equal load-path
                           (list (concat foreign "/packages/emacs-lib-core/src")))))
          (let ((load-path (list (funcall in-home "packages/emacs-lib-core/src")
                                 nil user)))
            (should-not (nemacs-main--relocate-load-path (concat home "/")))
            (should (equal load-path
                           (list (funcall in-home "packages/emacs-lib-core/src")
                                 nil user)))))
      (delete-directory home t))))

(ert-deftest nemacs-main-test/relocate-load-path-home-below-old-root ()
  "Entries already inside HOME stay when HOME lies below an inherited root."
  (let* ((old (directory-file-name (make-temp-file "nemacs-old" t)))
         (home (concat old "/stage/copy"))
         (core "packages/emacs-lib-core/src"))
    (unwind-protect
        (progn
          (make-directory (concat home "/" core) t)
          (make-directory (concat home "/extra") t)
          (let ((load-path (list (concat home "/" core) (concat home "/extra") nil
                                 (concat old "/" core))))
            (should-not (nemacs-main--relocate-load-path home))
            (should (equal load-path
                           (list (concat home "/" core) (concat home "/extra")
                                 nil)))))
      (delete-directory old t))))

(ert-deftest nemacs-main-test/xcb-face-context-precedes-user-loads ()
  (emacs-frame-reset)
  (unwind-protect
      (let* ((native-frame 'native-xcb-frame)
             (shared-frame (emacs-frame-make-frame))
             (nemacs-main-options '(:frontend xcb))
             (face-realized nil)
             (default-face-attrs nil)
             (call-order nil))
        (should (emacs-frame-p shared-frame))
        (emacs-frame-set-frame-parameter shared-frame 'background-color "white")
        ;; GUI creation may have published final display properties before
        ;; this preflight runs, while the face store still holds earlier specs.
        (emacs-frame-set-frame-parameter shared-frame 'display-type 'color)
        (emacs-frame-set-frame-parameter shared-frame 'display-depth 24)
        (emacs-frame-set-frame-parameter shared-frame 'display-color-cells 16777216)
        (emacs-frame-set-frame-parameter shared-frame 'background-mode 'light)
        (cl-letf (((symbol-function 'require) (lambda (&rest _) t))
                  ((symbol-function 'selected-frame) (lambda () native-frame))
                  ((symbol-function 'emacs-frame-selected-frame)
                   (lambda () shared-frame))
                  ((symbol-function 'nelisp-gui-xcb-display-properties)
                   (lambda () '(:display-type color :display-depth 24
                                :display-color-cells 16777216)))
                  ((symbol-function 'color-values)
                   (lambda (&rest _) '(65535 65535 65535)))
                  ((symbol-function 'emacs-frame-builtins-install-public-frame-queries)
                   (lambda () (push 'install-queries call-order) t))
                  ((symbol-function 'set-face-attribute)
                   (lambda (&rest attributes)
                     (setq default-face-attrs attributes))))
          (nemacs-main--prepare-xcb-fringe-face)
          (should (eq 'xcb (emacs-frame-backend shared-frame)))
          (should (eq 'xcb (emacs-frame-backend shared-frame)))
          (should (eq 'color (emacs-frame-frame-parameter
                              shared-frame 'display-type)))
          (should (= 24 (emacs-frame-frame-parameter
                         shared-frame 'display-depth)))
          (should (= 16777216 (emacs-frame-frame-parameter
                               shared-frame 'display-color-cells)))
          (should (eq 'light (emacs-frame-frame-parameter
                              shared-frame 'background-mode)))
          (should (equal "black"
                         (emacs-frame-frame-parameter
                          shared-frame 'foreground-color)))
          (should (equal "white"
                         (emacs-frame-frame-parameter
                          shared-frame 'background-color)))
          (should-not face-realized)
          (should (equal '(default native-xcb-frame
                           :foreground "black" :background "white")
                         default-face-attrs))
          (should (equal '(install-queries)
                         (nreverse call-order)))))
    (emacs-frame-reset)))

(ert-deftest nemacs-main-test/zz-color-frame-recalc-invalidates-realized-comment-face ()
  "A color startup recalc must discard FONT-LOCK-COMMENT-FACE's mono realization."
  (emacs-frame-reset)
  (require 'font-lock)
  ;; Load the GUI face realization layer only here. Loading it with this
  ;; test file would replace the core TUI redisplay handle API used above.
  (require 'emacs-redisplay)
  (unwind-protect
      (let* ((frame (selected-frame))
             (shared-frame (emacs-frame-make-frame))
             (face 'font-lock-comment-face)
             (region-buffer (generate-new-buffer
                             " *nemacs-main-region-face-test*"))
             (parameters '(display-type display-depth display-color-cells
                           background-mode))
             (old-color-cells (display-color-cells frame))
             (color-cells 2)
             (saved (mapcar (lambda (parameter)
                              (cons parameter (frame-parameter frame parameter)))
                            parameters))
             ;; Isolate the realization and its dependent caches so this test
             ;; can deliberately seed the stale mono result.
             (emacs-redisplay--face-frame frame)
             (emacs-redisplay--face-cache (make-hash-table :test 'equal))
             (emacs-redisplay--face-resolution-persistent-cache
              (make-hash-table :test 'equal))
             (emacs-redisplay--pixel-font-cache (make-hash-table :test 'equal))
             (emacs-redisplay--face-native-changed (make-hash-table :test 'equal))
             (emacs-redisplay--face-recalculated-specs (make-hash-table :test 'eq))
             (emacs-redisplay--visible-text-face-windows (make-hash-table :test 'eq))
             (emacs-redisplay--visible-line-face-windows (make-hash-table :test 'eq))
             (face-generation emacs-redisplay--face-generation)
             (real-shared-modify (symbol-function 'emacs-frame-modify-frame-parameters))
             (real-face-resolve (symbol-function 'nelisp-face-resolve)))
        (emacs-frame-register-native-twin shared-frame frame)
        (emacs-frame-modify-frame-parameters
         shared-frame '((display-type . mono) (display-depth . 1)
                        (display-color-cells . 2) (background-mode . light)))
        (modify-frame-parameters
         frame '((display-type . mono) (display-depth . 1)
                 (display-color-cells . 2) (background-mode . light)))
        (cl-letf (((symbol-function 'display-color-cells)
                   (lambda (&optional _frame) color-cells))
                  ((symbol-function 'emacs-frame-modify-frame-parameters)
                   (lambda (shared alist)
                     (funcall real-shared-modify shared alist)
                     (when (eq shared shared-frame)
                       (modify-frame-parameters frame alist))))
                  ((symbol-function 'nelisp-face-resolve)
                   (lambda (spec)
                     ;; Model the upstream startup registry, which still has
                     ;; the mono comment attributes after frame recalc.  The
                     ;; local GNU resolver must replace this stale entry for
                     ;; the selected glyph cascade.
                     (if (or (eq spec face)
                             (and (listp spec) (memq face spec)))
                         '(:foreground "dark red" :weight bold :slant italic)
                       (funcall real-face-resolve spec))))
                  ((symbol-function 'emacs-frame-builtins-install-public-frame-queries)
                   (lambda () t)))
          (unwind-protect
              (progn
                (face-spec-recalc face frame)
                (should-not (face-spec-set-match-display
                             '((class color) (min-colors 88) (background light))
                             frame))
                (should (eq 'unspecified
                            (face-attribute face :foreground frame t)))
                (should (eq 'italic (face-attribute face :slant frame t)))
                (should (eq 'bold (face-attribute face :weight frame t)))
                (let ((mono-realized (emacs-redisplay-realize-face face)))
                  (should (eq t (cdr (assq :bold mono-realized))))
                  (should (eq t (cdr (assq :italic mono-realized)))))
                (with-current-buffer region-buffer
                  (insert ";; comment text inside the active region")
                  (put-text-property (point-min) (point-max)
                                     'font-lock-face face)
                  (goto-char (point-max))
                  (set-mark (point-min))
                  (setq-local mark-active t transient-mark-mode t)
                  (let* ((position (+ (point-min) 3))
                         (tokens
                          (emacs-redisplay--display-tokens
                           (buffer-substring-no-properties
                            (point-min) (point-max))
                           (point-min) region-buffer nil))
                         (glyph (car tokens))
                         (merged-face
                          (emacs-redisplay--region-face
                           region-buffer position face))
                         (glyph-state
                          (emacs-redisplay--glyph-run-face-state
                           region-buffer position face nil))
                         (mono-region-realized (aref glyph-state 1)))
                    (should (equal (list 'region face) merged-face))
                    (should (eq t (cdr (assq :bold
                                             (emacs-redisplay-glyph-realized-face
                                              glyph)))))
                    (should (eq t (cdr (assq :bold mono-region-realized))))
                    (should (eq t (cdr (assq :italic mono-region-realized))))))
                (setq color-cells 256)
                (modify-frame-parameters
                 frame '((display-type . color) (display-depth . 24)
                         (display-color-cells . 16777216)
                         (background-mode . light)))
                (emacs-frame-modify-frame-parameters
                 shared-frame '((display-type . color) (display-depth . 24)
                                (display-color-cells . 16777216)
                                (background-mode . light)))
                (should (face-spec-set-match-display
                         '((class color) (min-colors 88) (background light))
                         frame))
                (should (emacs-redisplay--gnu-color-frame-p frame))
                (should (memq face
                              (nemacs-main--recalc-xcb-frame-face-specs
                               frame shared-frame)))
                (should (equal "Firebrick"
                               (face-attribute face :foreground frame t)))
                (should-not (memq (face-attribute face :slant frame t)
                                  '(italic oblique)))
                (should-not (memq (face-attribute face :weight frame t)
                                  '(bold semi-bold extra-bold ultra-bold
                                    heavy black)))
                ;; Do not shim neutral styles here: the active frame clause
                ;; must keep the mono clause out of the realized face.
                ;; The region text path realizes a cascade, with `region'
                ;; merged over the source comment face.  The source face's
                ;; old mono clause must not reappear through that merge.
                (with-current-buffer region-buffer
                  (let* ((tokens
                          (emacs-redisplay--display-tokens
                           (buffer-substring-no-properties
                            (point-min) (point-max))
                           (point-min) region-buffer nil))
                         (glyph (car tokens))
                         (region-realized
                          (emacs-redisplay-glyph-realized-face glyph)))
                    (should-not (assq :bold region-realized))
                    (should-not (assq :italic region-realized))))
                (let ((color-realized (emacs-redisplay-realize-face face)))
                  (should-not (assq :bold color-realized))
                  (should-not (assq :italic color-realized)))
                (should (> emacs-redisplay--face-generation face-generation)))
            (setq color-cells old-color-cells)
            (modify-frame-parameters frame saved)
            (face-spec-recalc face frame)
            (when (buffer-live-p region-buffer)
              (kill-buffer region-buffer)))))
    (emacs-frame-reset)))

(ert-deftest nemacs-main-test/gui-default-colors-are-black-on-white ()
  "The XCB startup helper sets frame color parameters and DEFAULT face colors."
  (let* ((frame (selected-frame))
         (old-foreground (face-attribute 'default :foreground frame t))
         (old-background (face-attribute 'default :background frame t))
         recorded)
    (unwind-protect
        (progn
          (cl-letf (((symbol-function 'emacs-frame-modify-frame-parameters)
                     (lambda (_shared-frame parameters)
                       (setq recorded parameters))))
            (when (fboundp 'nemacs-main--set-xcb-frame-default-colors)
              (nemacs-main--set-xcb-frame-default-colors
               frame 'test-shared-frame "black" "white")))
          (should (equal '((foreground-color . "black")
                           (background-color . "white"))
                         recorded))
          (should (equal "black"
                         (face-attribute 'default :foreground frame t)))
          (should (equal "white"
                         (face-attribute 'default :background frame t))))
      (set-face-attribute 'default frame
                          :foreground old-foreground
                          :background old-background))))

(ert-deftest nemacs-main-test/xcb-face-preflight-allows-unavailable-display ()
  (emacs-frame-reset)
  (unwind-protect
      (progn
        (require 'nelisp-gui-xcb)
        (let* ((native-frame 'native-xcb-frame)
             (shared-frame (emacs-frame-make-frame))
             (nemacs-main-options '(:frontend xcb))
             (recalculated nil))
        (cl-letf (((symbol-function 'require) (lambda (&rest _) t))
                  ((symbol-function 'selected-frame) (lambda () native-frame))
                  ((symbol-function 'emacs-frame-selected-frame)
                   (lambda () shared-frame))
                  ((symbol-function 'nelisp-gui-xcb-display-properties)
                   (lambda ()
                     (signal 'nelisp-gui-xcb-error '("display connection failed"))))
                  ((symbol-function 'face-spec-recalc)
                   (lambda (&rest _) (setq recalculated t)))
                  ((symbol-function 'set-face-attribute)
                   (lambda (&rest _) nil)))
          (should-not (nemacs-main--prepare-xcb-fringe-face))
          (should-not (emacs-frame-frame-parameter shared-frame 'display-type))
          (should-not recalculated))))
    (emacs-frame-reset)))

(ert-deftest nemacs-main-test/xcb-face-preflight-does-not-infer-dark-without-rgb ()
  (emacs-frame-reset)
  (unwind-protect
      (let* ((native-frame 'native-xcb-frame)
             (shared-frame (emacs-frame-make-frame))
             (nemacs-main-options '(:frontend xcb))
             (frame-background-mode nil)
             (recalculated nil))
        (cl-letf (((symbol-function 'require) (lambda (&rest _) t))
                  ((symbol-function 'selected-frame) (lambda () native-frame))
                  ((symbol-function 'emacs-frame-selected-frame)
                   (lambda () shared-frame))
                  ((symbol-function 'nelisp-gui-xcb-display-properties)
                   (lambda () '(:display-type color :display-depth 24
                                :display-color-cells 16777216)))
                  ((symbol-function 'color-values) (lambda (&rest _) nil))
                  ((symbol-function 'emacs-frame-builtins-install-public-frame-queries)
                   (lambda () t))
                  ((symbol-function 'face-spec-recalc)
                   (lambda (&rest _) (setq recalculated t)))
                  ((symbol-function 'set-face-attribute)
                   (lambda (&rest _) nil)))
          (nemacs-main--prepare-xcb-fringe-face)
          (should-not (emacs-frame-frame-parameter shared-frame 'background-mode))
          (should-not recalculated)))
    (emacs-frame-reset)))

;;;; C. Status banner shape

(ert-deftest nemacs-main-test/status-banner-format ()
  (nemacs-main-test--with-options '(:driver host)
    (let ((banner (nemacs-main-status-banner)))
      (should (stringp banner))
      (should (string-match-p "^-- nemacs " banner))
      (should (string-match-p "host driver" banner))
      (should (string-match-p "C-x C-c quit" banner)))))

(ert-deftest nemacs-main-test/status-banner-falls-back-driver ()
  (nemacs-main-test--with-options nil
    (let ((banner (nemacs-main-status-banner)))
      (should (string-match-p "host driver" banner)))))

;;;; D. apply-options

(ert-deftest nemacs-main-test/quit-sets-flag ()
  (nemacs-main-test--fresh-runner
    (should-not nemacs-main--quit-flag)
    (nemacs-main--quit)
    (should nemacs-main--quit-flag)))

;;;; F. nemacs-batch-main entry

(ert-deftest nemacs-main-test/batch-runs-and-returns-ok ()
  (let ((nemacs-initialized nil)
        (nemacs--initial-buffer nil)
        (nemacs-main-options '(:no-banner t)))
    (unwind-protect
        (should (eq 'ok (nemacs-batch-main)))
      (nemacs-uninit))))

(ert-deftest nemacs-main-test/apply-options-skips-legacy-image-loader-without-images ()
  "The .nlri path should not pay the legacy .nli loader cost."
  (let ((nemacs-initialized nil)
        (nemacs-main-options '(:images nil)))
    (cl-letf (((symbol-function 'nemacs-init) #'ignore)
              ((symbol-function 'require)
               (lambda (feature &optional _filename _noerror)
                 (when (eq feature 'image-loader)
                   (error "image-loader should stay lazy"))
                 feature)))
      (nemacs-main--startup))))

(ert-deftest nemacs-main-test/apply-options-loads-legacy-images-lazily ()
  "Legacy --load-image still restores .nli files on demand."
  (let ((nemacs-initialized nil)
        (nemacs-main-options '(:images ("legacy.nli")))
        (required nil)
        (loaded nil))
    (cl-letf (((symbol-function 'nemacs-init) #'ignore)
              ((symbol-function 'require)
               (lambda (feature &optional _filename _noerror)
                 (push feature required)
                 feature))
              ((symbol-function 'image-loader-load)
               (lambda (path restore-buffers)
                 (setq loaded (list path restore-buffers)))))
      (nemacs-main--startup)
      (should (equal required '(image-loader)))
      (should (equal loaded '("legacy.nli" t))))))

;;;; G. nemacs-main routes batch via :batch

(ert-deftest nemacs-main-test/nemacs-main-honours-batch-option ()
  (let ((nemacs-initialized nil)
        (nemacs--initial-buffer nil)
        (nemacs-main-options '(:batch t :no-banner t)))
    (unwind-protect
        (should (eq 'ok (nemacs-main)))
      (nemacs-uninit))))

;;;; H. TUI realise + shutdown lifecycle

(ert-deftest nemacs-main-test/realise-tui-fills-state ()
  (let ((nemacs-initialized nil)
        (nemacs--initial-buffer nil))
    (unwind-protect
        (nemacs-main-test--fresh-runner
          (nemacs-init t)
          (let ((h (nemacs-main--realise-tui)))
            (should h)
            (should nemacs-main--backend)
            (should nemacs-main--frame)
            (should nemacs-main--redisplay)
            ;; Current handle is wired to the runner's redisplay handle.
            (when (fboundp 'emacs-redisplay-current-handle)
              (should (eq h (emacs-redisplay-current-handle))))))
      (nemacs-main--shutdown-tui)
      (nemacs-uninit))))

(ert-deftest nemacs-main-test/realise-tui-reuses-prepared-process-state ()
  "Repeated realisation reuses in-process pure-Elisp TUI state."
  (let ((nemacs-initialized nil)
        (nemacs--initial-buffer nil))
    (unwind-protect
        (nemacs-main-test--fresh-runner
          (nemacs-init t)
          (let ((prepared (nemacs-main--prepare-tui-state))
                (backend nil)
                (frame nil))
            (should prepared)
            (setq backend nemacs-main--backend
                  frame nemacs-main--frame)
            (should backend)
            (should frame)
            (should nemacs-main--tui-state-prepared-p)
            (let ((h (nemacs-main--realise-tui)))
              (should (eq h prepared))
              (should (eq nemacs-main--backend backend))
              (should (eq nemacs-main--frame frame)))))
      (nemacs-main--shutdown-tui)
      (nemacs-uninit))))

(ert-deftest nemacs-main-test/shutdown-tui-clears-state ()
  (let ((nemacs-initialized nil)
        (nemacs--initial-buffer nil))
    (unwind-protect
        (nemacs-main-test--fresh-runner
          (nemacs-init t)
          (nemacs-main--realise-tui)
          (nemacs-main--shutdown-tui)
          (should-not nemacs-main--backend)
          (should-not nemacs-main--frame)
          (should-not nemacs-main--redisplay)
          (when (fboundp 'emacs-redisplay-current-handle)
            (should-not (emacs-redisplay-current-handle))))
      (nemacs-uninit))))

;;;; I. initial-paint is tolerant of broken state

(ert-deftest nemacs-main-test/initial-paint-handles-no-tui ()
  (nemacs-main-test--fresh-runner
    ;; No TUI realised → initial-paint is a no-op, never raises.
    (should (null (nemacs-main--initial-paint)))))

;;;; J. event-loop terminates when quit-flag is preset

(ert-deftest nemacs-main-test/event-loop-honours-quit-flag ()
  (nemacs-main-test--fresh-runner
    (setq nemacs-main--quit-flag t)
    ;; Quit flag set up-front → loop exits immediately.
    (should-not (nemacs-main--event-loop))))

(ert-deftest nemacs-main-test/event-loop-tick-idle-skips-repaint ()
  "An idle poll must not redisplay/flush the TUI canvas."
  (nemacs-main-test--fresh-runner
    (let ((nemacs-main--backend 'backend)
          (nemacs-main--frame 'frame)
          (nemacs-main--redisplay 'redisplay)
          (redisplays 0)
          (flushes 0))
      (cl-letf (((symbol-function 'nemacs-main--handle-sigcont)
                 (lambda () nil))
                ((symbol-function 'nemacs-main--handle-winsize)
                 (lambda () nil))
                ((symbol-function 'nemacs-main--drain-once)
                 (lambda (_) nil))
                ((symbol-function 'emacs-redisplay-redisplay)
                 (lambda (&rest _) (setq redisplays (1+ redisplays))))
                ((symbol-function 'emacs-redisplay-flush-frame)
                 (lambda (&rest _) (setq flushes (1+ flushes)))))
        (should-not (nemacs-main--event-loop-tick 0))
        (should (= 0 redisplays))
        (should (= 0 flushes))))))

(ert-deftest nemacs-main-test/event-loop-tick-activity-repaints-once ()
  "A key/input tick should repaint once after command dispatch."
  (nemacs-main-test--fresh-runner
    (let ((nemacs-main--backend 'backend)
          (nemacs-main--frame 'frame)
          (nemacs-main--redisplay 'redisplay)
          (redisplays 0)
          (flushes 0))
      (cl-letf (((symbol-function 'nemacs-main--handle-sigcont)
                 (lambda () nil))
                ((symbol-function 'nemacs-main--handle-winsize)
                 (lambda () nil))
                ((symbol-function 'nemacs-main--drain-once)
                 (lambda (_) t))
                ((symbol-function 'emacs-redisplay-redisplay)
                 (lambda (&rest _) (setq redisplays (1+ redisplays))))
                ((symbol-function 'emacs-redisplay-flush-frame)
                 (lambda (&rest _) (setq flushes (1+ flushes)))))
        (should (nemacs-main--event-loop-tick 0))
        (should (= 1 redisplays))
        (should (= 1 flushes))))))

(ert-deftest nemacs-main-test/idle-deadline-includes-repaint-time ()
  (nemacs-main-test--fresh-runner
    (let ((clock 100.0) (activity t) (elapsed nil)
          (nemacs-main--idle-since nil))
      (cl-letf (((symbol-function 'float-time) (lambda (&rest _) clock))
                ((symbol-function 'nemacs-main--handle-sigcont) (lambda () nil))
                ((symbol-function 'nemacs-main--handle-winsize) (lambda () nil))
                ((symbol-function 'nemacs-main--drain-input-burst) (lambda (_) activity))
                ((symbol-function 'emacs-timer-run-pending) (lambda () nil))
                ((symbol-function 'emacs-timer-reset-idle) (lambda () nil))
                ((symbol-function 'nemacs-main--repaint-tui) (lambda () (setq clock 100.4)))
                ((symbol-function 'emacs-timer-run-idle) (lambda (seconds) (setq elapsed seconds))))
        (nemacs-main--event-loop-tick 0)
        (setq activity nil)
        (nemacs-main--event-loop-tick 0)
        ;; A .2-second idle timer is already due after a .4-second repaint.
        (should (> elapsed .2))))))

(ert-deftest nemacs-main-test/event-loop-tick-burst-repaints-once ()
  "Queued input should drain in one tick and repaint once."
  (nemacs-main-test--fresh-runner
    (let ((nemacs-main--backend 'backend)
          (nemacs-main--frame 'frame)
          (nemacs-main--redisplay 'redisplay)
          (remaining 3)
          (drains 0)
          (repaints 0))
      (cl-letf (((symbol-function 'nemacs-main--handle-sigcont)
                 (lambda () nil))
                ((symbol-function 'nemacs-main--handle-winsize)
                 (lambda () nil))
                ((symbol-function 'nemacs-main--drain-once)
                 (lambda (_)
                   (when (> remaining 0)
                     (setq remaining (1- remaining)
                           drains (1+ drains))
                     t)))
                ((symbol-function 'nemacs-main--repaint-tui)
                 (lambda ()
                   (setq repaints (1+ repaints)))))
        (should (nemacs-main--event-loop-tick 0))
        (should (= 3 drains))
        (should (= 1 repaints))))))

(ert-deftest nemacs-main-test/event-loop-tick-burst-passes-insert-text-to-core ()
  "A printable input burst should reach the lightweight core as one hint."
  (nemacs-main-test--fresh-runner
    (let ((nemacs-main--backend 'backend)
          (nemacs-main--frame 'frame)
          (nemacs-main--redisplay (list :core t))
          (nemacs-main--repaint-hint nil)
          (nemacs-main--insert-repaint-hint (vector 'insert-char 0 1 1))
          (nemacs-main--insert-text-repaint-hint (vector 'insert-text "" 1 1))
          (events (list (list ?a 1 2)
                        (list ?b 2 3)
                        (list ?c 3 4)))
          (featurep-original (symbol-function 'featurep))
          (drains 0)
          (current-line-repaints 0)
          (full-repaints 0)
          captured-hint)
      (cl-letf (((symbol-function 'featurep)
                 (lambda (feature &optional subfeature)
                   (if (eq feature 'emacs-redisplay)
                       nil
                     (funcall featurep-original feature subfeature))))
                ((symbol-function 'nemacs-main--handle-sigcont)
                 (lambda () nil))
                ((symbol-function 'nemacs-main--handle-winsize)
                 (lambda () nil))
                ((symbol-function 'nemacs-main--drain-once)
                 (lambda (_)
                   (when events
                     (let ((ev (car events)))
                       (setq events (cdr events)
                             drains (1+ drains))
                       (nemacs-main--set-insert-repaint-hint
                        (nth 0 ev) (nth 1 ev) (nth 2 ev))
                       t))))
                ((symbol-function 'emacs-redisplay-core-repaint-current-line)
                 (lambda (_handle _frame hint)
                   (setq current-line-repaints (1+ current-line-repaints)
                         captured-hint (append hint nil))))
                ((symbol-function 'emacs-redisplay-core-repaint)
                 (lambda (&rest _)
                   (setq full-repaints (1+ full-repaints)))))
        (should (nemacs-main--event-loop-tick 0))
        (should (= 3 drains))
        (should (= 1 current-line-repaints))
        (should (= 0 full-repaints))
        (should (equal captured-hint (list 'insert-text "abc" 1 4)))
        (should-not nemacs-main--repaint-hint)))))

(ert-deftest nemacs-main-test/drain-input-burst-obeys-limit ()
  "Burst draining is bounded when input never goes idle."
  (nemacs-main-test--fresh-runner
    (let ((nemacs-main--input-burst-limit 4)
          (drains 0))
      (cl-letf (((symbol-function 'nemacs-main--drain-once)
                 (lambda (_)
                   (setq drains (1+ drains))
                   t)))
        (should (nemacs-main--drain-input-burst 0))
        (should (= 4 drains))))))

(ert-deftest nemacs-main-test/drain-input-burst-coalesces-insert-hints ()
  "Multiple consecutive inserts in one burst become one insert-text hint."
  (nemacs-main-test--fresh-runner
    (let ((remaining 2)
          (nemacs-main--repaint-hint nil)
          (nemacs-main--insert-repaint-hint (vector 'insert-char 0 1 1))
          (nemacs-main--insert-text-repaint-hint (vector 'insert-text "" 1 1)))
      (cl-letf (((symbol-function 'nemacs-main--drain-once)
                 (lambda (_)
                   (when (> remaining 0)
                     (setq remaining (1- remaining))
                     (nemacs-main--set-insert-repaint-hint
                      (if (= remaining 1) ?a ?b)
                      (- 2 remaining)
                      (- 3 remaining))
                     t))))
        (should (nemacs-main--drain-input-burst 0))
        (should (eq nemacs-main--repaint-hint
                    nemacs-main--insert-text-repaint-hint))
        (should (equal (append nemacs-main--repaint-hint nil)
                       (list 'insert-text "ab" 1 3)))))))

(ert-deftest nemacs-main-test/drain-input-burst-drops-mixed-hint ()
  "Mixed burst commands should force a full lightweight repaint."
  (nemacs-main-test--fresh-runner
    (let ((remaining 2)
          (nemacs-main--repaint-hint nil)
          (nemacs-main--insert-repaint-hint (vector 'insert-char 0 1 1)))
      (cl-letf (((symbol-function 'nemacs-main--drain-once)
                 (lambda (_)
                   (cond
                    ((= remaining 2)
                     (setq remaining 1)
                     (nemacs-main--set-insert-repaint-hint ?a 1 2)
                     t)
                    ((= remaining 1)
                     (setq remaining 0
                           nemacs-main--repaint-hint 'current-line)
                     t)
                    (t nil)))))
        (should (nemacs-main--drain-input-burst 0))
        (should-not nemacs-main--repaint-hint)))))

;;;; K. shell wrapper surface

(defconst nemacs-main-test--bin
  (expand-file-name
   "../bin/nemacs"
   (file-name-directory (or load-file-name buffer-file-name)))
  "Path to bin/nemacs from the test file.")

(defun nemacs-main-test--write-cold-source-stub (path)
  "Write a source-route standalone-reader test double to PATH."
  (with-temp-file path
    (insert "#!/usr/bin/env sh\n")
    (insert "case \"$1\" in\n")
    (insert "  --load)\n")
    (insert "    image=$(sed -n 's/.*nelisp--arena-dump-image-stream \"\\([^\"]*\\)\").*/\\1/p' \"$2\")\n")
    (insert "    if [ -e \"$image\" ]; then printf 'stale-present:%s\\n' \"$0\" >> \"$NEMACS_TEST_BUILD_LOG\"; fi\n")
    (insert "    printf 'build:%s\\n' \"$0\" >> \"$NEMACS_TEST_BUILD_LOG\"\n")
    (insert "    printf 'flat-image\\n' > \"$image\"\n")
    (insert "    exit 0 ;;\n")
    (insert "  --cold-load-from) cat >/dev/null; exit 0 ;;\n")
    (insert "  *) exit 2 ;;\n")
    (insert "esac\n"))
  (set-file-modes path #o755))

(ert-deftest nemacs-main-test/shell-wrapper-version ()
  (when (file-executable-p nemacs-main-test--bin)
    (let ((out (with-output-to-string
                 (with-current-buffer standard-output
                   (call-process nemacs-main-test--bin nil t nil
                                 "--version")))))
      (should (string-match-p "nemacs 0\\.1\\.0" out)))))

(ert-deftest nemacs-main-test/shell-wrapper-print-paths ()
  (when (file-executable-p nemacs-main-test--bin)
    (let ((out (with-output-to-string
                 (with-current-buffer standard-output
                   (call-process nemacs-main-test--bin nil t nil
                                 "--print-paths")))))
      (should (string-match-p "NEMACS_HOME" out))
      (should (string-match-p "NEMACS_DRIVER" out))
      (should (string-match-p "NEMACS_COLD_CACHE_ROOT" out))
      (should (string-match-p "NEMACS_COLD_CACHE_KEY" out))
      (should (string-match-p "NEMACS_NELISP_IDENTITY_PATH" out))
      (should (string-match-p "NEMACS_BATCH_RUNTIME_IMAGE" out))
      (should (string-match-p "NEMACS_INTERACTIVE_RUNTIME_IMAGE" out))
      (should (string-match-p "NEMACS_VENDOR_CORE_RUNTIME_IMAGE" out)))))

(ert-deftest nemacs-main-test/shell-wrapper-help-distinguishes-image-kinds ()
  (when (file-executable-p nemacs-main-test--bin)
    (let ((out (with-output-to-string
                 (with-current-buffer standard-output
                   (call-process nemacs-main-test--bin nil t nil
                                 "--help")))))
      (should (string-match-p "--runtime-image FILE load a NeLisp \\.nlri" out))
      (should (string-match-p "--runtime-image auto" out))
      (should (string-match-p "--load-image FILE legacy" out))
      (should (string-match-p "--doctor" out)))))

(ert-deftest nemacs-main-test/shell-wrapper-batch-eval ()
  (when (file-executable-p nemacs-main-test--bin)
    (let ((out (with-output-to-string
                 (with-current-buffer standard-output
                   (call-process nemacs-main-test--bin nil t nil
                                 "--batch" "--no-banner"
                                 "--eval"
                                 "(princ (format \"BATCH=%S\\n\" t))")))))
      (should (string-match-p "BATCH=t" out)))))

(ert-deftest nemacs-main-test/shell-wrapper-q-and-quick-skip-fixture-init ()
  "UX #18 session A end-to-end: a normal run loads a fixture init.el; `-q'
skips loading it (leaving `inhibit-startup-screen' at its nil default); `-Q'
also skips it and sets `inhibit-startup-screen' non-nil.  Mirrors real
Emacs's `-q'/`-Q' contract."
  (when (file-executable-p nemacs-main-test--bin)
    (let ((dir (file-name-as-directory
                (make-temp-file "nemacs-main-test-fixture-" t))))
      (unwind-protect
          (progn
            (with-temp-file (expand-file-name "init.el" dir)
              (insert "(princ \"FIXTURE-INIT-LOADED\\n\")\n"))
            (let ((process-environment
                   (cons (format "NEMACS_USER_EMACS_DIRECTORY=%s" dir)
                         process-environment))
                  (gate-eval
                   (concat
                    "(princ (format \"init-file-user=%S "
                    "inhibit-startup-screen=%S\\n\" "
                    "init-file-user inhibit-startup-screen))")))
              (let ((normal-out
                     (with-output-to-string
                       (with-current-buffer standard-output
                         (call-process nemacs-main-test--bin nil t nil
                                       "--driver=host" "--batch" "--no-banner"
                                       "--eval" gate-eval)))))
                (should (string-match-p "FIXTURE-INIT-LOADED" normal-out))
                (should (string-match-p "init-file-user=\"\"" normal-out))
                (should (string-match-p "inhibit-startup-screen=nil" normal-out)))
              (let ((q-out
                     (with-output-to-string
                       (with-current-buffer standard-output
                         (call-process nemacs-main-test--bin nil t nil
                                       "--driver=host" "--batch" "--no-banner"
                                       "-q" "--eval" gate-eval)))))
                (should-not (string-match-p "FIXTURE-INIT-LOADED" q-out))
                (should (string-match-p "init-file-user=nil" q-out))
                (should (string-match-p "inhibit-startup-screen=nil" q-out)))
              (let ((quick-out
                     (with-output-to-string
                       (with-current-buffer standard-output
                         (call-process nemacs-main-test--bin nil t nil
                                       "--driver=host" "--batch" "--no-banner"
                                       "-Q" "--eval" gate-eval)))))
                (should-not (string-match-p "FIXTURE-INIT-LOADED" quick-out))
                (should (string-match-p "init-file-user=nil" quick-out))
                (should (string-match-p "inhibit-startup-screen=t" quick-out)))))
        (when (file-directory-p dir)
          (delete-directory dir t))))))

(ert-deftest nemacs-main-test/shell-wrapper-host-batch-uses-clean-emacs ()
  "The host batch driver should not load user init or site-start files."
  (when (file-executable-p nemacs-main-test--bin)
    (let ((stub (make-temp-file "nemacs-main-test-emacs-" nil ".sh")))
      (unwind-protect
          (progn
            (with-temp-file stub
              (insert "#!/usr/bin/env sh\n")
              (insert "for arg in \"$@\"; do printf '<%s>\\n' \"$arg\"; done\n"))
            (set-file-modes stub #o755)
            (let* ((process-environment
                    (cons (format "NEMACS_EMACS=%s" stub)
                          process-environment))
                   (out (with-output-to-string
                          (with-current-buffer standard-output
                            (call-process nemacs-main-test--bin nil t nil
                                          "--driver=host"
                                          "--batch" "--no-banner"
                                          "--eval"
                                          "(princ \"clean\\n\")")))))
              (should (string-match-p "\\`<-Q>\n<--batch>\n<--eval>" out))
              (should (string-match-p
                       "native-comp-enable-subr-trampolines nil"
                       out))))
        (when (file-exists-p stub)
          (delete-file stub))))))

(ert-deftest nemacs-main-test/shell-wrapper-host-loads-standard-libraries ()
  "The host batch driver should keep -l compatible with Emacs libraries."
  (when (file-executable-p nemacs-main-test--bin)
    (let ((out (with-output-to-string
                 (with-current-buffer standard-output
                   (call-process nemacs-main-test--bin nil t nil
                                 "--driver=host"
                                 "--batch" "--no-banner"
                                 "-l" "ert"
                                 "-l" "help-mode"
                                 "--eval"
                                 (concat
                                  "(princ (format "
                                  "\"ERT=%S HELP=%S DESCRIBE=%S\\n\" "
                                  "(fboundp (quote ert-run-tests-batch-and-exit)) "
                                  "(featurep (quote help-mode)) "
                                  "(boundp (quote describe-symbol-backends))))"))))))
      (should (string-match-p "ERT=t HELP=t DESCRIBE=t" out)))))

(ert-deftest nemacs-main-test/shell-wrapper-standalone-reader-receives-repl-input ()
  "The pure standalone reader path should receive REPL bootstrap input."
  (when (file-executable-p nemacs-main-test--bin)
    (let* ((nelisp-dir (make-temp-file "nemacs-main-test-nelisp-" t))
           (nelisp-stub (expand-file-name "nelisp-standalone-reader" nelisp-dir))
           (capture (make-temp-file "nemacs-main-test-boot-" nil ".el"))
           (bootstrap-repl (make-temp-file "nemacs-main-test-bootstrap-" nil ".repl"))
           (load-file (make-temp-file "nemacs-main-test-load-" nil ".el"))
           (extra-load-path (make-temp-file "nemacs-main-test-load-path-" t)))
      (unwind-protect
          (progn
            (with-temp-file nelisp-stub
              (insert "#!/usr/bin/env sh\n")
              (insert "printf '%s\\n' \"$@\" > \"$NEMACS_TEST_CAPTURE.args\"\n")
              (insert "cat > \"$NEMACS_TEST_CAPTURE\"\n")
              (insert "exit 0\n"))
            (with-temp-file bootstrap-repl
              (insert ";;; test repl bootstrap\n")
              (insert "(setq nemacs-main-test--bootstrap-repl t)\n"))
            (with-temp-file load-file
              (insert "(setq nemacs-main-test--loaded t)\n"))
            (set-file-modes nelisp-stub #o755)
            (let* ((process-environment
                    (append (list (format "NEMACS_NELISP=%s" nelisp-stub)
                                  (format "NEMACS_TEST_CAPTURE=%s" capture)
                                  (format "NEMACS_BOOTSTRAP_REPL=%s" bootstrap-repl)
                                  "NEMACS_DISABLE_COLD_CACHE=1"
                                  "NEMACS_BOOTSTRAP_BUNDLE=none"
                                  "NELISP_HOME=/tmp/nemacs-test-nelisp")
                            process-environment))
                   (status
                    (call-process nemacs-main-test--bin nil nil nil
                                  "--driver=nelisp"
                                  "--batch" "--no-banner"
                                  "-Q"
                                  "-L" extra-load-path
                                  "-l" load-file
                                  "--eval"
                                  "(setq nemacs-main-test--standalone 42)"
                                  "-f" "nemacs-main-test--after-batch")))
              (should (= 0 status)))
            (with-temp-buffer
              (insert-file-contents capture)
              (let ((boot (buffer-string)))
                (should (string-match-p "test repl bootstrap" boot))
                (should (string-match-p "(require 'nemacs-main)" boot))
                (should (string-match-p "(nemacs-main)" boot))
                (should (string-match-p
                         (regexp-quote extra-load-path)
                         boot))
                (should (string-match-p (regexp-quote load-file) boot))
                (should (string-match-p
                         (regexp-quote
                          ":command-line (list \"--eval\" \"(setq nemacs-main-test--standalone 42)\")")
                         boot))
                (should (string-match-p
                         (regexp-quote ":funcall (list 'nemacs-main-test--after-batch)")
                         boot))))
            (with-temp-buffer
              (insert-file-contents (concat capture ".args"))
              (should (string-match-p "\\`--repl\n--no-prompt\n--no-print\n" (buffer-string)))))
        (when (file-exists-p nelisp-stub)
          (delete-file nelisp-stub))
        (when (file-exists-p nelisp-dir)
          (delete-directory nelisp-dir))
        (when (file-exists-p capture)
          (delete-file capture))
        (when (file-exists-p (concat capture ".args"))
          (delete-file (concat capture ".args")))
        (when (file-exists-p bootstrap-repl)
          (delete-file bootstrap-repl))
        (when (file-exists-p load-file)
          (delete-file load-file))
        (when (file-directory-p extra-load-path)
          (delete-directory extra-load-path))))))

(ert-deftest nemacs-main-test/shell-wrapper-standalone-reader-execs-runtime-image ()
  "Runtime images should use the standalone-reader exec command directly."
  (when (file-executable-p nemacs-main-test--bin)
    (let* ((nelisp-dir (make-temp-file "nemacs-main-test-nelisp-" t))
           (nelisp-stub (expand-file-name "nelisp-standalone-reader" nelisp-dir))
           (runtime-image (make-temp-file "nemacs-main-test-runtime-" nil ".nlri"))
           (capture (make-temp-file "nemacs-main-test-runtime-args-" nil ".txt")))
      (unwind-protect
          (progn
            (with-temp-file runtime-image
              (insert ";;; nelisp-runtime-image source-v1\n")
              (insert "(progn\n(setq nemacs-main-test-runtime-image t)\n)\n"))
            (with-temp-file nelisp-stub
              (insert "#!/usr/bin/env sh\n")
              (insert "printf '%s\\n' \"$@\" > \"$NEMACS_TEST_CAPTURE\"\n")
              (insert "exit 0\n"))
            (set-file-modes nelisp-stub #o755)
            (let* ((process-environment
                    (append (list (format "NEMACS_NELISP=%s" nelisp-stub)
                                  (format "NEMACS_TEST_CAPTURE=%s" capture)
                                  "NEMACS_DISABLE_COLD_CACHE=1"
                                  "NEMACS_BOOTSTRAP_BUNDLE=none"
                                  "NELISP_HOME=/tmp/nemacs-test-nelisp")
                            process-environment))
                   (status nil)
                   (out (with-output-to-string
                          (with-current-buffer standard-output
                            (setq status
                                  (call-process nemacs-main-test--bin nil t nil
                                                "--driver=nelisp"
                                                "--batch" "--no-banner"
                                                "--runtime-image" runtime-image
                                                "--eval" "42"))))))
              (should (= 0 status))
              (should (equal out ""))
              (with-temp-buffer
                (insert-file-contents capture)
                (let ((text (buffer-string)))
                  (should (string-match-p "\\`exec-runtime-image\n" text))
                  (should (string-match-p
                           (regexp-quote (concat runtime-image "\n"))
                           text))
                  (should (string-match-p "(require 'nemacs-main)" text))))))
        (when (file-exists-p nelisp-stub)
          (delete-file nelisp-stub))
        (when (file-exists-p nelisp-dir)
          (delete-directory nelisp-dir))
        (when (file-exists-p runtime-image)
          (delete-file runtime-image))
        (when (file-exists-p capture)
          (delete-file capture))))))

(ert-deftest nemacs-main-test/shell-wrapper-default-cold-cache-aot-then-hits ()
  "The default XDG cache should AOT once and reuse the flat image thereafter."
  (when (file-executable-p nemacs-main-test--bin)
    (let* ((root (make-temp-file "nemacs-main-test-default-cold-" t))
           (nelisp-stub (expand-file-name "nelisp-standalone-reader" root))
           (bootstrap (expand-file-name "nemacs-bootstrap.el" root))
           (bootstrap-repl (expand-file-name "nemacs-bootstrap.repl" root))
           (capture (expand-file-name "capture" root))
           (cache-root (expand-file-name "nemacs" root))
           (compile-args (concat capture ".compile"))
           (prepare-args (concat capture ".prepare"))
           (launch-args (concat capture ".launch")))
      (unwind-protect
          (progn
            (with-temp-file nelisp-stub
              (insert "#!/usr/bin/env sh\n")
              (insert "case \"$1\" in\n")
              (insert "  compile-elisp-artifact)\n")
              (insert "    printf '%s\\n' \"$@\" > \"$NEMACS_TEST_CAPTURE.compile\"\n")
              (insert "    output=\n")
              (insert "    while [ \"$#\" -gt 0 ]; do\n")
              (insert "      if [ \"$1\" = --output ]; then output=$2; shift 2; else shift; fi\n")
              (insert "    done\n")
              (insert "    printf 'artifact\\n' > \"$output\"\n")
              (insert "    printf 'manifest\\n' > \"$output.manifest.el\"\n")
              (insert "    exit 0 ;;\n")
              (insert "  compile-runtime-image)\n")
              (insert "    printf '%s\\n' \"$@\" > \"$NEMACS_TEST_CAPTURE.prepare\"\n")
              (insert "    printf 'flat-image-cache=hit\\n'\n")
              (insert "    exit 0 ;;\n")
              (insert "  *)\n")
              (insert "    printf '%s\\n' \"$@\" > \"$NEMACS_TEST_CAPTURE.launch\"\n")
              (insert "    cat > \"$NEMACS_TEST_CAPTURE\"\n")
              (insert "    exit 0 ;;\n")
              (insert "esac\n"))
            (with-temp-file bootstrap
              (insert "(defun nemacs-main-test--aot-fixture () 42)\n"))
            (with-temp-file bootstrap-repl
              (insert ";;; default-cold-bootstrap-must-not-replay\n"))
            (set-file-modes nelisp-stub #o755)
            (let ((process-environment
                   (append
                    (list (format "NEMACS_NELISP=%s" nelisp-stub)
                          (format "NEMACS_TEST_CAPTURE=%s" capture)
                          (format "NEMACS_BOOTSTRAP_BUNDLE=%s" bootstrap)
                          (format "NEMACS_BOOTSTRAP_REPL=%s" bootstrap-repl)
                          (format "XDG_CACHE_HOME=%s" root)
                          "NEMACS_COLD_CACHE_ROOT="
                          "NEMACS_COLD_ARTIFACT="
                          "NEMACS_COLD_IMAGE="
                          "NEMACS_DISABLE_COLD_CACHE="
                          "NEMACS_COLD_SOURCE_ROUTE=0"
                          "NEMACS_FLAT_ARTIFACT_CACHE=1"
                          "NEMACS_COLD_LOCK_TIMEOUT=1"
                          "NELISP_HOME=/tmp/nemacs-test-nelisp")
                    process-environment)))
              (should (= 0
                         (call-process nemacs-main-test--bin nil nil nil
                                       "--driver=nelisp"
                                       "--batch" "--no-banner")))
              (let* ((entries (directory-files cache-root t "\\`[^.]"))
                     (cache-entry (car entries))
                     (artifact (expand-file-name "nemacs-bootstrap.neln"
                                                 cache-entry))
                     (image (expand-file-name "nemacs-bootstrap.flat.nlri"
                                              cache-entry)))
                (should (= 1 (length entries)))
                (should (file-readable-p compile-args))
                (with-temp-buffer
                  (insert-file-contents compile-args)
                  (let ((args (buffer-string)))
                    (should (string-match-p "\\`compile-elisp-artifact\n" args))
                    (should (string-match-p (regexp-quote bootstrap) args))
                    (should (string-match-p (regexp-quote artifact) args))
                    (should (string-match-p "--native-policy\nopportunistic\n"
                                            args))))
                (with-temp-buffer
                  (insert-file-contents prepare-args)
                  (let ((args (buffer-string)))
                    (should (string-match-p "\\`compile-runtime-image\n" args))
                    (should (string-match-p (regexp-quote artifact) args))
                    (should (string-match-p (regexp-quote image) args))))
                (with-temp-buffer
                  (insert-file-contents launch-args)
                  (should (string-match-p
                           (concat "\\`--cold-load-from\n"
                                   (regexp-quote image)
                                   "\n--no-prompt\n--no-print\n")
                           (buffer-string))))
                (delete-file compile-args)
                (should (= 0
                           (call-process nemacs-main-test--bin nil nil nil
                                         "--driver=nelisp"
                                         "--batch" "--no-banner")))
                (should-not (file-exists-p compile-args)))))
        (when (file-directory-p root)
          (delete-directory root t))))))

(ert-deftest nemacs-main-test/shell-wrapper-cold-cache-keys-binary-identity ()
  "Cold images should be keyed by binary identity under the configured root."
  (when (file-executable-p nemacs-main-test--bin)
    (let* ((root (make-temp-file "nemacs-main-test-identity-cold-" t))
           (bin-a-dir (expand-file-name "bin-a" root))
           (bin-b-dir (expand-file-name "bin-b" root))
           (bin-a (expand-file-name "nelisp" bin-a-dir))
           (bin-b (expand-file-name "nelisp" bin-b-dir))
           (bootstrap (expand-file-name "nemacs-bootstrap.el" root))
           (cache-root (expand-file-name "configured-cache" root))
           (build-log (expand-file-name "builds" root)))
      (unwind-protect
          (progn
            (make-directory bin-a-dir t)
            (make-directory bin-b-dir t)
            (nemacs-main-test--write-cold-source-stub bin-a)
            (copy-file bin-a bin-b t)
            (set-file-modes bin-b #o755)
            (set-file-times bin-a (seconds-to-time 1000000000))
            (set-file-times bin-b (seconds-to-time 1000000002))
            (with-temp-file bootstrap
              (insert "(defun nemacs-main-test--identity-fixture () 42)\n"))
            (let ((base-env
                   (list (format "NEMACS_TEST_BUILD_LOG=%s" build-log)
                         (format "NEMACS_BOOTSTRAP_BUNDLE=%s" bootstrap)
                         (format "NEMACS_COLD_CACHE_ROOT=%s" cache-root)
                         "NEMACS_COLD_ARTIFACT="
                         "NEMACS_COLD_IMAGE="
                         "NEMACS_COLD_SIDECAR="
                         "NEMACS_DISABLE_COLD_CACHE="
                         "NEMACS_FLAT_ARTIFACT_CACHE=0"
                         "NEMACS_COLD_LOCK_TIMEOUT=1"
                         "NELISP_HOME=/tmp/nemacs-test-nelisp")))
              (let (runs)
                (dolist (binary (list bin-a bin-a bin-b bin-b))
                  (let ((process-environment
                         (append (cons (format "NEMACS_NELISP=%s" binary)
                                       base-env)
                                 process-environment))
                        (stderr (make-temp-file "nemacs-main-test-cold-stderr-")))
                    (unwind-protect
                        (let ((status
                               (call-process nemacs-main-test--bin nil
                                             (list nil stderr) nil
                                             "--driver=nelisp"
                                             "--batch" "--no-banner")))
                          (with-temp-buffer
                            (insert-file-contents stderr)
                            (push (cons status (buffer-string)) runs)))
                      (when (file-exists-p stderr)
                        (delete-file stderr)))))
                (setq runs (nreverse runs))
                (dolist (run runs)
                  (should (= 0 (car run))))
                (should (string-match-p "flat-image-cache=rebuilt"
                                        (cdr (nth 0 runs))))
                (should (string-match-p "flat-image-cache=hit"
                                        (cdr (nth 1 runs))))
                (should (string-match-p "flat-image-cache=rebuilt"
                                        (cdr (nth 2 runs))))
                (should (string-match-p "flat-image-cache=hit"
                                        (cdr (nth 3 runs))))))
            (let ((entries (directory-files cache-root t "\\`[^.]")))
              (should (= 2 (length entries)))
              (dolist (entry entries)
                (let ((image (expand-file-name
                              "nemacs-bootstrap.flat.nlri" entry))
                      (sidecar (expand-file-name
                                "nemacs-bootstrap.flat.nlri.srcinputs" entry)))
                  (should (file-readable-p image))
                  (should (file-readable-p sidecar))
                  (with-temp-buffer
                    (insert-file-contents sidecar)
                    (should (string-match-p "\\`v2\nnelisp-cache-key="
                                            (buffer-string)))
                    (should (string-match-p "\npath=" (buffer-string)))
                    (should (string-match-p "\nsize=" (buffer-string)))
                    (should (string-match-p "\nmtime=" (buffer-string)))))))
            (with-temp-buffer
              (insert-file-contents build-log)
              (should (= 2 (count-lines (point-min) (point-max))))
              (should-not (string-match-p "stale-present:" (buffer-string)))
              (should (string-match-p (regexp-quote (concat "build:" bin-a))
                                      (buffer-string)))
              (should (string-match-p (regexp-quote (concat "build:" bin-b))
                                      (buffer-string)))))
        (when (file-directory-p root)
          (delete-directory root t))))))

(ert-deftest nemacs-main-test/shell-wrapper-cold-cache-removes-stale-image-on-miss ()
  "An identity miss on explicit cache paths should remove the old image first."
  (when (file-executable-p nemacs-main-test--bin)
    (let* ((root (make-temp-file "nemacs-main-test-stale-image-" t))
           (bin-a-dir (expand-file-name "bin-a" root))
           (bin-b-dir (expand-file-name "bin-b" root))
           (bin-a (expand-file-name "nelisp" bin-a-dir))
           (bin-b (expand-file-name "nelisp" bin-b-dir))
           (bootstrap (expand-file-name "nemacs-bootstrap.el" root))
           (artifact (expand-file-name "shared.neln" root))
           (image (expand-file-name "shared.flat.nlri" root))
           (sidecar (concat image ".srcinputs"))
           (build-log (expand-file-name "builds" root)))
      (unwind-protect
          (progn
            (make-directory bin-a-dir t)
            (make-directory bin-b-dir t)
            (nemacs-main-test--write-cold-source-stub bin-a)
            (copy-file bin-a bin-b t)
            (set-file-modes bin-b #o755)
            (set-file-times bin-a (seconds-to-time 1000000000))
            (set-file-times bin-b (seconds-to-time 1000000002))
            (with-temp-file bootstrap
              (insert "(defun nemacs-main-test--stale-image-fixture () 42)\n"))
            (let ((base-env
                   (list (format "NEMACS_TEST_BUILD_LOG=%s" build-log)
                         (format "NEMACS_BOOTSTRAP_BUNDLE=%s" bootstrap)
                         (format "NEMACS_COLD_CACHE_ROOT=%s"
                                 (expand-file-name "unused-cache" root))
                         (format "NEMACS_COLD_ARTIFACT=%s" artifact)
                         (format "NEMACS_COLD_IMAGE=%s" image)
                         (format "NEMACS_COLD_SIDECAR=%s" sidecar)
                         "NEMACS_DISABLE_COLD_CACHE="
                         "NEMACS_FLAT_ARTIFACT_CACHE=0"
                         "NEMACS_COLD_LOCK_TIMEOUT=1"
                         "NELISP_HOME=/tmp/nemacs-test-nelisp")))
              (dolist (binary (list bin-a bin-b bin-b))
                (let ((process-environment
                       (append (cons (format "NEMACS_NELISP=%s" binary)
                                     base-env)
                               process-environment)))
                  (should (= 0
                             (call-process nemacs-main-test--bin nil nil nil
                                           "--driver=nelisp"
                                           "--batch" "--no-banner"))))))
            (with-temp-buffer
              (insert-file-contents build-log)
              (should (= 2 (count-lines (point-min) (point-max))))
              (should-not (string-match-p "stale-present:" (buffer-string)))
              (should (string-match-p (regexp-quote (concat "build:" bin-a))
                                      (buffer-string)))
              (should (string-match-p (regexp-quote (concat "build:" bin-b))
                                      (buffer-string))))
            (should (file-readable-p image))
            (should (file-readable-p sidecar)))
        (when (file-directory-p root)
          (delete-directory root t))))))

(ert-deftest nemacs-main-test/shell-wrapper-cold-cache-can-be-disabled ()
  "The explicit disable switch should preserve the normal REPL bootstrap."
  (when (file-executable-p nemacs-main-test--bin)
    (let* ((root (make-temp-file "nemacs-main-test-disable-cold-" t))
           (nelisp-stub (expand-file-name "nelisp-standalone-reader" root))
           (bootstrap-repl (expand-file-name "nemacs-bootstrap.repl" root))
           (capture (expand-file-name "capture" root))
           (args-path (concat capture ".args")))
      (unwind-protect
          (progn
            (with-temp-file nelisp-stub
              (insert "#!/usr/bin/env sh\n")
              (insert "printf '%s\\n' \"$@\" > \"$NEMACS_TEST_CAPTURE.args\"\n")
              (insert "cat > \"$NEMACS_TEST_CAPTURE\"\n")
              (insert "exit 0\n"))
            (with-temp-file bootstrap-repl
              (insert ";;; disabled-cold-normal-bootstrap\n"))
            (set-file-modes nelisp-stub #o755)
            (let ((process-environment
                   (append
                    (list (format "NEMACS_NELISP=%s" nelisp-stub)
                          (format "NEMACS_TEST_CAPTURE=%s" capture)
                          (format "NEMACS_BOOTSTRAP_REPL=%s" bootstrap-repl)
                          (format "XDG_CACHE_HOME=%s" root)
                          "NEMACS_BOOTSTRAP_BUNDLE=none"
                          "NEMACS_COLD_ARTIFACT="
                          "NEMACS_COLD_IMAGE="
                          "NEMACS_DISABLE_COLD_CACHE=1"
                          "NELISP_HOME=/tmp/nemacs-test-nelisp")
                    process-environment)))
              (should (= 0
                         (call-process nemacs-main-test--bin nil nil nil
                                       "--driver=nelisp"
                                       "--batch" "--no-banner"))))
            (with-temp-buffer
              (insert-file-contents args-path)
              (should (string-match-p "\\`--repl\n--no-prompt\n--no-print\n"
                                      (buffer-string))))
            (with-temp-buffer
              (insert-file-contents capture)
              (should (string-match-p "disabled-cold-normal-bootstrap"
                                      (buffer-string))))
            (should-not (file-directory-p (expand-file-name "nemacs" root))))
        (when (file-directory-p root)
          (delete-directory root t))))))

(ert-deftest nemacs-main-test/shell-wrapper-stale-artifact-is-recompiled-once ()
  "A validator miss should rebuild the bootstrap artifact, then retry flat prepare."
  (when (file-executable-p nemacs-main-test--bin)
    (let* ((root (make-temp-file "nemacs-main-test-stale-cold-" t))
           (nelisp-stub (expand-file-name "nelisp-standalone-reader" root))
           (bootstrap (expand-file-name "nemacs-bootstrap.el" root))
           (bootstrap-repl (expand-file-name "nemacs-bootstrap.repl" root))
           (artifact (expand-file-name "stale.neln" root))
           (manifest (concat artifact ".manifest.el"))
           (image (expand-file-name "stale.flat.nlri" root))
           (capture (expand-file-name "capture" root))
           (compile-marker (concat capture ".compiled"))
           (prepare-log (concat capture ".prepare")))
      (unwind-protect
          (progn
            (with-temp-file nelisp-stub
              (insert "#!/usr/bin/env sh\n")
              (insert "case \"$1\" in\n")
              (insert "  compile-runtime-image)\n")
              (insert "    printf 'prepare\\n' >> \"$NEMACS_TEST_CAPTURE.prepare\"\n")
              (insert "    test -f \"$NEMACS_TEST_CAPTURE.compiled\" || exit 44\n")
              (insert "    printf 'flat-image-cache=rebuilt\\n'; exit 0 ;;\n")
              (insert "  compile-elisp-artifact)\n")
              (insert "    : > \"$NEMACS_TEST_CAPTURE.compiled\"\n")
              (insert "    output=\n")
              (insert "    while [ \"$#\" -gt 0 ]; do\n")
              (insert "      if [ \"$1\" = --output ]; then output=$2; shift 2; else shift; fi\n")
              (insert "    done\n")
              (insert "    printf 'fresh-artifact\\n' > \"$output\"\n")
              (insert "    printf 'fresh-manifest\\n' > \"$output.manifest.el\"\n")
              (insert "    exit 0 ;;\n")
              (insert "  *) cat > \"$NEMACS_TEST_CAPTURE\"; exit 0 ;;\n")
              (insert "esac\n"))
            (with-temp-file bootstrap
              (insert "(defun nemacs-main-test--stale-fixture () 42)\n"))
            (with-temp-file bootstrap-repl
              (insert ";;; stale fallback marker\n"))
            (with-temp-file artifact
              (insert "stale-artifact\n"))
            (with-temp-file manifest
              (insert "stale-manifest\n"))
            (set-file-modes nelisp-stub #o755)
            (let ((process-environment
                   (append
                    (list (format "NEMACS_NELISP=%s" nelisp-stub)
                          (format "NEMACS_TEST_CAPTURE=%s" capture)
                          (format "NEMACS_BOOTSTRAP_BUNDLE=%s" bootstrap)
                          (format "NEMACS_BOOTSTRAP_REPL=%s" bootstrap-repl)
                          (format "NEMACS_COLD_ARTIFACT=%s" artifact)
                          (format "NEMACS_COLD_IMAGE=%s" image)
                          "NEMACS_DISABLE_COLD_CACHE="
                          "NEMACS_COLD_SOURCE_ROUTE=0"
                          "NEMACS_FLAT_ARTIFACT_CACHE=1"
                          "NEMACS_COLD_LOCK_TIMEOUT=1"
                          "NELISP_HOME=/tmp/nemacs-test-nelisp")
                    process-environment)))
              (should (= 0
                         (call-process nemacs-main-test--bin nil nil nil
                                       "--driver=nelisp"
                                       "--batch" "--no-banner"))))
            (should (file-readable-p compile-marker))
            (with-temp-buffer
              (insert-file-contents prepare-log)
              (should (= 2 (count-lines (point-min) (point-max)))))
            (with-temp-buffer
              (insert-file-contents artifact)
              (should (equal (buffer-string) "fresh-artifact\n"))))
        (when (file-directory-p root)
          (delete-directory root t))))))

;; Rejecting a damaged artifact depends on `compile-runtime-image' exiting
;; non-zero.  It returned 0 on failure until 2026-07-26, so a corrupt cache
;; would have been treated as ready and launched; nothing covered that.
(ert-deftest nemacs-main-test/shell-wrapper-corrupt-cached-artifact-is-rebuilt ()
  "A corrupt cached artifact should be rejected and rebuilt, not launched as-is."
  (when (file-executable-p nemacs-main-test--bin)
    (let* ((root (make-temp-file "nemacs-main-test-corrupt-cold-" t))
           (nelisp-stub (expand-file-name "nelisp-standalone-reader" root))
           (bootstrap (expand-file-name "nemacs-bootstrap.el" root))
           (bootstrap-repl (expand-file-name "nemacs-bootstrap.repl" root))
           (capture (expand-file-name "capture" root))
           (cache-root (expand-file-name "nemacs" root))
           (artifact (expand-file-name "nemacs-bootstrap.neln" cache-root))
           (image (expand-file-name "nemacs-bootstrap.flat.nlri" cache-root))
           (compile-args (concat capture ".compile"))
           (prepare-args (concat capture ".prepare"))
           (launch-args (concat capture ".launch")))
      (unwind-protect
          (progn
            (make-directory cache-root t)
            (with-temp-file artifact
              (insert "corrupt\n"))
            (with-temp-file (concat artifact ".manifest.el")
              (insert "manifest\n"))
            (with-temp-file nelisp-stub
              (insert "#!/usr/bin/env sh\n")
              (insert "case \"$1\" in\n")
              (insert "  compile-elisp-artifact)\n")
              (insert "    printf '%s\\n' \"$@\" > \"$NEMACS_TEST_CAPTURE.compile\"\n")
              (insert "    output=\n")
              (insert "    while [ \"$#\" -gt 0 ]; do\n")
              (insert "      if [ \"$1\" = --output ]; then output=$2; shift 2; else shift; fi\n")
              (insert "    done\n")
              (insert "    printf 'artifact\\n' > \"$output\"\n")
              (insert "    printf 'manifest\\n' > \"$output.manifest.el\"\n")
              (insert "    exit 0 ;;\n")
              (insert "  compile-runtime-image)\n")
              (insert "    printf '%s\\n' \"$@\" >> \"$NEMACS_TEST_CAPTURE.prepare\"\n")
              (insert "    input=\n")
              (insert "    while [ \"$#\" -gt 0 ]; do\n")
              (insert "      if [ \"$1\" = --input ]; then input=$2; shift 2; else shift; fi\n")
              (insert "    done\n")
              (insert "    if grep -q corrupt \"$input\"; then\n")
              (insert "      exit 1\n")
              (insert "    else\n")
              (insert "      printf 'flat-image-cache=rebuilt\\n'\n")
              (insert "      exit 0\n")
              (insert "    fi ;;\n")
              (insert "  *)\n")
              (insert "    printf '%s\\n' \"$@\" > \"$NEMACS_TEST_CAPTURE.launch\"\n")
              (insert "    cat > \"$NEMACS_TEST_CAPTURE\"\n")
              (insert "    exit 0 ;;\n")
              (insert "esac\n"))
            (with-temp-file bootstrap
              (insert "(defun nemacs-main-test--corrupt-fixture () 42)\n"))
            (with-temp-file bootstrap-repl
              (insert ";;; corrupt-cold-bootstrap-must-not-replay\n"))
            (set-file-modes nelisp-stub #o755)
            (let ((process-environment
                   (append
                    (list (format "NEMACS_NELISP=%s" nelisp-stub)
                          (format "NEMACS_TEST_CAPTURE=%s" capture)
                          (format "NEMACS_BOOTSTRAP_BUNDLE=%s" bootstrap)
                          (format "NEMACS_BOOTSTRAP_REPL=%s" bootstrap-repl)
                          (format "XDG_CACHE_HOME=%s" root)
                          (format "NEMACS_COLD_ARTIFACT=%s" artifact)
                          (format "NEMACS_COLD_IMAGE=%s" image)
                          "NEMACS_DISABLE_COLD_CACHE="
                          "NEMACS_COLD_SOURCE_ROUTE=0"
                          "NEMACS_FLAT_ARTIFACT_CACHE=1"
                          "NEMACS_COLD_LOCK_TIMEOUT=1"
                          "NELISP_HOME=/tmp/nemacs-test-nelisp")
                    process-environment)))
              (should (= 0
                         (call-process nemacs-main-test--bin nil nil nil
                                       "--driver=nelisp"
                                       "--batch" "--no-banner")))
              (should (file-readable-p compile-args))
              (with-temp-buffer
                (insert-file-contents prepare-args)
                (goto-char (point-min))
                (let ((count 0))
                  (while (search-forward "compile-runtime-image" nil t)
                    (setq count (1+ count)))
                  (should (= 2 count))))
              (with-temp-buffer
                (insert-file-contents launch-args)
                (should (string-match-p
                         (concat "\\`--cold-load-from\n" (regexp-quote image) "\n")
                         (buffer-string))))
              (with-temp-buffer
                (insert-file-contents artifact)
                (should-not (string-match-p "corrupt" (buffer-string))))))
        (when (file-directory-p root)
          (delete-directory root t))))))

;; `acquire_cold_cache_lock' takes the lock with `mkdir', records the owning
;; pid, reclaims a dead owner's directory and releases on EXIT/INT/TERM/HUP.
;; None of that was exercised: this is the only test that starts two
;; launchers at once.
(ert-deftest nemacs-main-test/shell-wrapper-concurrent-first-run-compiles-once ()
  "Two concurrent first runs should compile exactly once under the cold-cache lock."
  (when (file-executable-p nemacs-main-test--bin)
    (let* ((root (make-temp-file "nemacs-main-test-concurrent-cold-" t))
           (nelisp-stub (expand-file-name "nelisp-standalone-reader" root))
           (bootstrap (expand-file-name "nemacs-bootstrap.el" root))
           (bootstrap-repl (expand-file-name "nemacs-bootstrap.repl" root))
           (capture (expand-file-name "capture" root))
           (artifact (expand-file-name "nemacs-bootstrap.neln" root))
           (image (expand-file-name "nemacs-bootstrap.flat.nlri" root))
           (lock-dir (concat image ".lock"))
           (compile-args (concat capture ".compile")))
      (unwind-protect
          (progn
            (with-temp-file nelisp-stub
              (insert "#!/usr/bin/env sh\n")
              (insert "case \"$1\" in\n")
              (insert "  compile-elisp-artifact)\n")
              (insert "    printf 'compiled\\n' >> \"$NEMACS_TEST_CAPTURE.compile\"\n")
              (insert "    sleep 2\n")
              (insert "    output=\n")
              (insert "    while [ \"$#\" -gt 0 ]; do\n")
              (insert "      if [ \"$1\" = --output ]; then output=$2; shift 2; else shift; fi\n")
              (insert "    done\n")
              (insert "    printf 'artifact\\n' > \"$output\"\n")
              (insert "    printf 'manifest\\n' > \"$output.manifest.el\"\n")
              (insert "    exit 0 ;;\n")
              (insert "  compile-runtime-image)\n")
              (insert "    printf 'prepare\\n' >> \"$NEMACS_TEST_CAPTURE.prepare\"\n")
              (insert "    printf 'flat-image-cache=hit\\n'\n")
              (insert "    exit 0 ;;\n")
              (insert "  *)\n")
              (insert "    printf '%s\\n' \"$@\" > \"$NEMACS_TEST_CAPTURE.launch\"\n")
              (insert "    cat > \"$NEMACS_TEST_CAPTURE\"\n")
              (insert "    exit 0 ;;\n")
              (insert "esac\n"))
            (with-temp-file bootstrap
              (insert "(defun nemacs-main-test--concurrent-fixture () 42)\n"))
            (with-temp-file bootstrap-repl
              (insert ";;; concurrent-cold-bootstrap-must-not-replay\n"))
            (set-file-modes nelisp-stub #o755)
            (let* ((process-environment
                    (append
                     (list (format "NEMACS_NELISP=%s" nelisp-stub)
                           (format "NEMACS_TEST_CAPTURE=%s" capture)
                           (format "NEMACS_BOOTSTRAP_BUNDLE=%s" bootstrap)
                           (format "NEMACS_BOOTSTRAP_REPL=%s" bootstrap-repl)
                           (format "NEMACS_COLD_ARTIFACT=%s" artifact)
                           (format "NEMACS_COLD_IMAGE=%s" image)
                           "NEMACS_DISABLE_COLD_CACHE="
                           "NEMACS_COLD_SOURCE_ROUTE=0"
                           "NEMACS_FLAT_ARTIFACT_CACHE=1"
                           "NEMACS_COLD_LOCK_TIMEOUT=30"
                           "NELISP_HOME=/tmp/nemacs-test-nelisp")
                     process-environment))
                   (proc-a (start-process "nemacs-main-test-concurrent-a" nil
                                          nemacs-main-test--bin
                                          "--driver=nelisp" "--batch" "--no-banner"))
                   (proc-b (start-process "nemacs-main-test-concurrent-b" nil
                                          nemacs-main-test--bin
                                          "--driver=nelisp" "--batch" "--no-banner"))
                   ;; The fixture's mocked `compile-elisp-artifact' step
                   ;; sleeps 2s, so both launches together should clear
                   ;; well inside a fraction of a minute; 60s left no
                   ;; slack for scheduling variance on a loaded machine
                   ;; and made this the flakiest test in the suite.  300s
                   ;; keeps proving the same thing (one compile for two
                   ;; concurrent first runs) with room for that variance.
                   (wait-budget-seconds 300)
                   (deadline (+ (float-time) wait-budget-seconds)))
              (while (and (< (float-time) deadline)
                          (or (process-live-p proc-a) (process-live-p proc-b)))
                (accept-process-output nil 0.2))
              (when (or (process-live-p proc-a) (process-live-p proc-b))
                (ert-fail (format "concurrent nemacs launches did not finish within %s seconds"
                                  wait-budget-seconds)))
              (should (= 0 (process-exit-status proc-a)))
              (should (= 0 (process-exit-status proc-b))))
            (should (file-readable-p compile-args))
            (with-temp-buffer
              (insert-file-contents compile-args)
              (should (= 1 (count-lines (point-min) (point-max)))))
            (should-not (file-directory-p lock-dir)))
        (when (file-directory-p root)
          (delete-directory root t))))))

(ert-deftest nemacs-main-test/shell-wrapper-prefers-validated-cold-image ()
  "A validated flat image should start without replaying the bootstrap."
  (when (file-executable-p nemacs-main-test--bin)
    (let* ((nelisp-dir (make-temp-file "nemacs-main-test-nelisp-" t))
           (nelisp-stub (expand-file-name "nelisp-standalone-reader" nelisp-dir))
           (artifact (make-temp-file "nemacs-main-test-cold-" nil ".neln"))
           (manifest (concat artifact ".manifest.el"))
           (image (concat artifact ".flat.nlri"))
           (bootstrap-repl (make-temp-file "nemacs-main-test-bootstrap-" nil ".repl"))
           (capture (make-temp-file "nemacs-main-test-cold-boot-" nil ".el"))
           (prepare-args (concat capture ".prepare"))
           (launch-args (concat capture ".launch")))
      (unwind-protect
          (progn
            (with-temp-file nelisp-stub
              (insert "#!/usr/bin/env sh\n")
              (insert "if [ \"$1\" = compile-runtime-image ]; then\n")
              (insert "  printf '%s\\n' \"$@\" > \"$NEMACS_TEST_CAPTURE.prepare\"\n")
              (insert "  printf 'flat-image-cache=hit image=%s\\n' \"$NEMACS_COLD_IMAGE\"\n")
              (insert "  exit 0\n")
              (insert "fi\n")
              (insert "printf '%s\\n' \"$@\" > \"$NEMACS_TEST_CAPTURE.launch\"\n")
              (insert "cat > \"$NEMACS_TEST_CAPTURE\"\n"))
            (with-temp-file bootstrap-repl
              (insert ";;; bootstrap-must-not-be-replayed\n"))
            (with-temp-file manifest
              (insert "(:format fixture)\n"))
            (set-file-modes nelisp-stub #o755)
            (let* ((process-environment
                    (append (list (format "NEMACS_NELISP=%s" nelisp-stub)
                                  (format "NEMACS_TEST_CAPTURE=%s" capture)
                                  (format "NEMACS_BOOTSTRAP_REPL=%s" bootstrap-repl)
                                  (format "NEMACS_COLD_ARTIFACT=%s" artifact)
                                  (format "NEMACS_COLD_IMAGE=%s" image)
                                  "NEMACS_DISABLE_COLD_CACHE="
                                  "NEMACS_FLAT_ARTIFACT_CACHE=1"
                                  "NEMACS_BOOTSTRAP_BUNDLE=none"
                                  "NELISP_HOME=/tmp/nemacs-test-nelisp")
                            process-environment))
                   (status
                    (call-process nemacs-main-test--bin nil nil nil
                                  "--driver=nelisp" "--batch" "--no-banner"
                                  "--eval" "(setq cold-session-option 42)")))
              (should (= 0 status)))
            (with-temp-buffer
              (insert-file-contents prepare-args)
              (should
               (equal
                (buffer-string)
                (mapconcat
                 #'identity
                 (list "compile-runtime-image"
                       "--flat-artifact-cache"
                       "--runtime" nelisp-stub
                       "--input" artifact
                       "--output" image "")
                 "\n"))))
            (with-temp-buffer
              (insert-file-contents launch-args)
              (should
               (equal
                (buffer-string)
                (mapconcat
                 #'identity
                 (list "--cold-load-from" image
                       "--no-prompt" "--no-print" "")
                 "\n"))))
            (with-temp-buffer
              (insert-file-contents capture)
              (let ((boot (buffer-string)))
                (should-not (string-match-p "bootstrap-must-not-be-replayed" boot))
                (should-not (string-match-p "BOOTSTRAP_REPL" boot))
                (should (string-match-p "setq default-directory" boot))
                (should (string-match-p "cold-session-option 42" boot)))))
        (dolist (path (list nelisp-stub artifact manifest bootstrap-repl capture
                            prepare-args launch-args))
          (when (file-exists-p path)
            (delete-file path)))
        (when (file-directory-p nelisp-dir)
          (delete-directory nelisp-dir))))))

(ert-deftest nemacs-main-test/shell-wrapper-cold-prepare-falls-back ()
  "A failed cold prepare must use the normal bootstrap, not a stale image."
  (when (file-executable-p nemacs-main-test--bin)
    (let* ((nelisp-dir (make-temp-file "nemacs-main-test-nelisp-" t))
           (nelisp-stub (expand-file-name "nelisp-standalone-reader" nelisp-dir))
           (artifact (make-temp-file "nemacs-main-test-cold-" nil ".neln"))
           (manifest (concat artifact ".manifest.el"))
           (image (concat artifact ".flat.nlri"))
           (bootstrap-repl (make-temp-file "nemacs-main-test-bootstrap-" nil ".repl"))
           (capture (make-temp-file "nemacs-main-test-cold-fallback-" nil ".el"))
           (launch-args (concat capture ".launch")))
      (unwind-protect
          (progn
            (with-temp-file nelisp-stub
              (insert "#!/usr/bin/env sh\n")
              (insert "if [ \"$1\" = compile-runtime-image ]; then exit 44; fi\n")
              (insert "printf '%s\\n' \"$@\" > \"$NEMACS_TEST_CAPTURE.launch\"\n")
              (insert "cat > \"$NEMACS_TEST_CAPTURE\"\n"))
            (with-temp-file bootstrap-repl
              (insert ";;; fallback-bootstrap-marker\n"))
            (with-temp-file manifest
              (insert "(:format fixture)\n"))
            (set-file-modes nelisp-stub #o755)
            (let* ((process-environment
                    (append (list (format "NEMACS_NELISP=%s" nelisp-stub)
                                  (format "NEMACS_TEST_CAPTURE=%s" capture)
                                  (format "NEMACS_BOOTSTRAP_REPL=%s" bootstrap-repl)
                                  (format "NEMACS_COLD_ARTIFACT=%s" artifact)
                                  (format "NEMACS_COLD_IMAGE=%s" image)
                                  "NEMACS_DISABLE_COLD_CACHE="
                                  "NEMACS_FLAT_ARTIFACT_CACHE=1"
                                  "NEMACS_BOOTSTRAP_BUNDLE=none"
                                  "NELISP_HOME=/tmp/nemacs-test-nelisp")
                            process-environment))
                   (status
                    (call-process nemacs-main-test--bin nil nil nil
                                  "--driver=nelisp" "--batch" "--no-banner")))
              (should (= 0 status)))
            (with-temp-buffer
              (insert-file-contents launch-args)
              (should
               (string-match-p "\\`--repl\n--no-prompt\n--no-print\n"
                               (buffer-string))))
            (with-temp-buffer
              (insert-file-contents capture)
              (should (string-match-p "fallback-bootstrap-marker"
                                      (buffer-string)))))
        (dolist (path (list nelisp-stub artifact manifest bootstrap-repl capture
                            launch-args))
          (when (file-exists-p path)
            (delete-file path)))
        (when (file-directory-p nelisp-dir)
          (delete-directory nelisp-dir))))))

(ert-deftest nemacs-main-test/shell-wrapper-standalone-reader-cleans-temp-on-nonzero ()
  "The REPL standalone-reader path should remove its boot input on failure."
  (when (file-executable-p nemacs-main-test--bin)
    (let* ((nelisp-dir (make-temp-file "nemacs-main-test-nelisp-" t))
           (nelisp-stub (expand-file-name "nelisp-standalone-reader" nelisp-dir))
           (bootstrap-repl (make-temp-file "nemacs-main-test-bootstrap-" nil ".repl"))
           (seen-path (make-temp-file "nemacs-main-test-seen-" nil ".txt")))
      (unwind-protect
          (progn
            (with-temp-file nelisp-stub
              (insert "#!/usr/bin/env sh\n")
              (insert "readlink /proc/$$/fd/0 > \"$NEMACS_TEST_SEEN_PATH\" 2>/dev/null || printf 'unknown\\n' > \"$NEMACS_TEST_SEEN_PATH\"\n")
              (insert "cat >/dev/null\n")
              (insert "exit 42\n"))
            (with-temp-file bootstrap-repl
              (insert ";;; test repl bootstrap\n"))
            (set-file-modes nelisp-stub #o755)
            (let* ((process-environment
                    (append (list (format "NEMACS_NELISP=%s" nelisp-stub)
                                  (format "NEMACS_TEST_SEEN_PATH=%s" seen-path)
                                  (format "NEMACS_BOOTSTRAP_REPL=%s" bootstrap-repl)
                                  "NEMACS_DISABLE_COLD_CACHE=1"
                                  "NEMACS_BOOTSTRAP_BUNDLE=none"
                                  "NELISP_HOME=/tmp/nemacs-test-nelisp")
                            process-environment))
                   (status
                    (call-process nemacs-main-test--bin nil nil nil
                                  "--driver=nelisp"
                                  "--batch" "--no-banner"
                                  "--eval" "42")))
              (should (= 42 status)))
            (with-temp-buffer
              (insert-file-contents seen-path)
              (let ((boot-path (replace-regexp-in-string
                                "\n\\'" "" (buffer-string))))
                (should (string-match-p "nemacs-repl-boot\\." boot-path))
                (should-not (file-exists-p boot-path)))))
        (when (file-exists-p nelisp-stub)
          (delete-file nelisp-stub))
        (when (file-exists-p nelisp-dir)
          (delete-directory nelisp-dir))
        (when (file-exists-p bootstrap-repl)
          (delete-file bootstrap-repl))
        (when (file-exists-p seen-path)
          (delete-file seen-path))))))

(ert-deftest nemacs-main-test/shell-wrapper-doctor-reports-nelisp-eval-failure ()
  "Doctor output should distinguish NeLisp driver health from nemacs boot."
  (when (file-executable-p nemacs-main-test--bin)
    (let ((emacs-stub (make-temp-file "nemacs-main-test-emacs-" nil ".sh"))
          (nelisp-stub (make-temp-file "nemacs-main-test-nelisp-" nil ".sh")))
      (unwind-protect
          (progn
            (with-temp-file emacs-stub
              (insert "#!/usr/bin/env sh\n")
              (insert "printf 'HOST=ok\\n'\n"))
            (with-temp-file nelisp-stub
              (insert "#!/usr/bin/env sh\n")
              (insert "case \"$1:$2\" in\n")
              (insert "  --version:) printf 'nelisp test\\n'; exit 0 ;;\n")
              (insert "  --eval:42) printf '42\\n'; exit 0 ;;\n")
              (insert "  --eval:*) printf 'panic: eval_inner\\n' >&2; exit 134 ;;\n")
              (insert "esac\n")
              (insert "exit 2\n"))
            (set-file-modes emacs-stub #o755)
            (set-file-modes nelisp-stub #o755)
            (let* ((process-environment
                    (append (list (format "NEMACS_EMACS=%s" emacs-stub)
                                  (format "NEMACS_NELISP=%s" nelisp-stub)
                                  "NELISP_HOME=/tmp/nemacs-test-nelisp")
                            process-environment))
                   (status nil)
                   (out (with-output-to-string
                          (with-current-buffer standard-output
                            (setq status
                                  (call-process nemacs-main-test--bin nil t nil
                                                "--doctor"))))))
              (should (= 1 status))
              (should (string-match-p "host-batch: ok" out))
              (should (string-match-p "nemacs-host-batch: ok" out))
              (should (string-match-p "nelisp-literal-eval: ok" out))
              (should (string-match-p "nelisp-list-eval: fail" out))
              (should (string-match-p "panic: eval_inner" out))))
        (when (file-exists-p emacs-stub)
          (delete-file emacs-stub))
        (when (file-exists-p nelisp-stub)
          (delete-file nelisp-stub))))))

(ert-deftest nemacs-main-test/shell-wrapper-doctor-accepts-standalone-reader ()
  "Doctor should treat the pure-Elisp standalone reader's exit value as eval output."
  (when (file-executable-p nemacs-main-test--bin)
    (let ((emacs-stub (make-temp-file "nemacs-main-test-emacs-" nil ".sh"))
          (nelisp-dir (make-temp-file "nemacs-main-test-nelisp-" t)))
      (let ((nelisp-stub (expand-file-name "nelisp-standalone-reader" nelisp-dir)))
        (unwind-protect
            (progn
              (with-temp-file emacs-stub
                (insert "#!/usr/bin/env sh\n")
                (insert "printf 'HOST=ok\\n'\n"))
              (with-temp-file nelisp-stub
                (insert "#!/usr/bin/env sh\n")
                (insert "case \"$1:$2\" in\n")
                (insert "  --eval:42) exit 42 ;;\n")
                (insert "  --eval:'(+ 40 2)') exit 42 ;;\n")
                (insert "  *) exit 42 ;;\n")
                (insert "esac\n"))
              (set-file-modes emacs-stub #o755)
              (set-file-modes nelisp-stub #o755)
              (let* ((process-environment
                      (append (list (format "NEMACS_EMACS=%s" emacs-stub)
                                    (format "NEMACS_NELISP=%s" nelisp-stub)
                                    "NELISP_HOME=/tmp/nemacs-test-nelisp")
                              process-environment))
                     (status nil)
                     (out (with-output-to-string
                            (with-current-buffer standard-output
                              (setq status
                                    (call-process nemacs-main-test--bin nil t nil
                                                  "--doctor"))))))
                (should (= 0 status))
                (should (string-match-p "nelisp-driver-kind: standalone-reader" out))
                (should (string-match-p "nelisp-version: skip" out))
                (should (string-match-p "nelisp-literal-eval: ok" out))
                (should (string-match-p "nelisp-list-eval: ok" out))
                (should (string-match-p "summary: ok" out))))
          (when (file-exists-p emacs-stub)
            (delete-file emacs-stub))
          (when (file-directory-p nelisp-dir)
            (delete-directory nelisp-dir t)))))))

;;;; G. Track C — keymap + interactive entry

(ert-deftest nemacs-main-test/init-keymap-binds-quit ()
  "`nemacs-main--init-keymap' binds quit keys to local interactive callbacks."
  (let ((nemacs-main--global-keymap nil))
    (let ((m (nemacs-main--init-keymap)))
      (should (keymapp m))
      (dolist (key '("C-x C-c" "C-c C-q"))
        (let ((command (lookup-key m (kbd key))))
          (should (functionp command))
          (should (commandp command))
          (should-not (symbolp command)))))))

(ert-deftest nemacs-main-test/init-keymap-idempotent ()
  "Re-calling `nemacs-main--init-keymap' should return the same map."
  (let ((nemacs-main--global-keymap nil))
    (let ((m1 (nemacs-main--init-keymap))
          (m2 (nemacs-main--init-keymap)))
      (should (eq m1 m2)))))

(ert-deftest nemacs-main-test/init-keymap-builds-single-key-cache ()
  "Prepared runtime images should have a direct ASCII lookup cache."
  (skip-unless (fboundp 'self-insert-command))
  (let ((nemacs-main--global-keymap nil)
        (nemacs-main--single-key-cache nil)
        (nemacs-main--single-key-cache-map nil))
    (let ((m (nemacs-main--init-keymap)))
      (should (vectorp nemacs-main--single-key-cache))
      (should (eq m nemacs-main--single-key-cache-map))
      (should (eq 'self-insert-command
                  (aref nemacs-main--single-key-cache ?a)))
      (should (eq 'self-insert-command
                  (nemacs-main--lookup-single-key ?a))))))

(ert-deftest nemacs-main-test/ensure-keymap-after-feature-load-rebuilds-missing-edit-bindings ()
  "A keymap created before edit commands load should be repaired later."
  (skip-unless (and (fboundp 'self-insert-command)
                    (fboundp 'newline)))
  (let ((nemacs-main--global-keymap (make-sparse-keymap)))
    (should-not (eq 'self-insert-command
                    (lookup-key nemacs-main--global-keymap (vector ?a))))
    (nemacs-main--ensure-keymap-after-feature-load)
    (should (eq 'self-insert-command
                (lookup-key nemacs-main--global-keymap (vector ?a))))
    (should (eq 'newline
                (lookup-key nemacs-main--global-keymap (vector 13))))))

(ert-deftest nemacs-main-test/install-keymap-host-sets-overriding ()
  "Under interactive Emacs the host install should set
`overriding-terminal-local-map' to our map."
  ;; ERT runs under noninteractive, so simulate the interactive
  ;; case by binding `noninteractive' to nil locally.
  (let ((noninteractive nil)
        (overriding-terminal-local-map nil)
        (nemacs-main--global-keymap nil))
    (nemacs-main--install-keymap-host)
    (should overriding-terminal-local-map)
    (should (keymapp overriding-terminal-local-map))
    (should (commandp (lookup-key overriding-terminal-local-map
                                  (kbd "C-x C-c"))))
    (nemacs-main--uninstall-keymap-host)
    (should-not overriding-terminal-local-map)))

(ert-deftest nemacs-main-test/install-keymap-host-skips-batch ()
  "Under noninteractive Emacs (= --batch) the install is a no-op."
  (let ((noninteractive t)
        (overriding-terminal-local-map nil)
        (nemacs-main--global-keymap nil))
    (nemacs-main--install-keymap-host)
    (should-not overriding-terminal-local-map)))

(ert-deftest nemacs-main-test/kill-sets-quit-flag-without-emacs-exit ()
  "`nemacs-main-kill' should at minimum mark the quit flag.
We cannot let it call `kill-emacs' here (= would tear down the
test runner), so flet around it."
  (cl-letf* ((kill-called nil)
             ((symbol-function 'kill-emacs)
              (lambda (&rest _) (setq kill-called t))))
    (let ((nemacs-main--quit-flag nil))
      (nemacs-main-kill 0)
      (should nemacs-main--quit-flag)
      (should kill-called))))

;;;; H. Track E — nelisp driver TTY wiring

(ert-deftest nemacs-main-test/enable-tty-skips-when-builtins-absent ()
  "When `terminal-raw-mode-enter' is unbound, the enable call should
just return nil and not raise — host driver path leaves TTY alone."
  (cl-letf (((symbol-function 'fboundp)
             (lambda (sym)
               (if (memq sym '(terminal-raw-mode-enter
                               read-stdin-byte-available))
                   nil
                 (let ((real (intern-soft (symbol-name sym))))
                   (and real (functionp real)))))))
    (let ((nemacs-main--tty-raw-active nil)
          (emacs-tui-event-input-fn nil))
      (should-not (nemacs-main--enable-tty-raw-input))
      (should-not nemacs-main--tty-raw-active)
      (should-not emacs-tui-event-input-fn))))

(ert-deftest nemacs-main-test/disable-tty-restores-state ()
  "Disable should clear raw-active flag and unset input-fn."
  (let ((nemacs-main--tty-raw-active t)
        (emacs-tui-event-input-fn 'placeholder))
    (cl-letf* ((leave-called nil)
               ((symbol-function 'terminal-raw-mode-leave)
                (lambda () (setq leave-called t))))
      (nemacs-main--disable-tty-raw-input)
      (should-not nemacs-main--tty-raw-active)
      (should-not emacs-tui-event-input-fn)
      (should leave-called))))

(ert-deftest nemacs-main-test/key-event-translation-control ()
  "A key plist with `control' modifier should fold to the Emacs
ASCII control-byte encoding."
  (let* ((ev (list :type 'key :char ?c :mods '(control)))
         (k (nemacs-main--key-event->key ev)))
    (should (= k ?\C-c))))

(ert-deftest nemacs-main-test/key-event-translation-plain-char ()
  "A key plist with no modifiers and an ASCII char returns the char."
  (let* ((ev (list :type 'key :char ?a :mods nil))
         (k (nemacs-main--key-event->key ev)))
    (should (= k ?a))))

(ert-deftest nemacs-main-test/dispatch-key-event-runs-bound-cmd ()
  "Dispatching a key event whose translated key is bound in the
keymap should run the command and clear the prefix."
  (let* ((nemacs-main--global-keymap (make-sparse-keymap))
         (nemacs-main--prefix-keys [])
         (ran-cmd nil))
    (defun nemacs-main-test--dummy-cmd ()
      (interactive)
      (setq ran-cmd t))
    (define-key nemacs-main--global-keymap (vector ?a)
                'nemacs-main-test--dummy-cmd)
    (nemacs-main--dispatch-key-event (list :type 'key :char ?a :mods nil))
    (should ran-cmd)
    (should (equal [] nemacs-main--prefix-keys))))

(ert-deftest nemacs-main-test/dispatch-key-event-sets-last-command-event-from-name ()
  "Dispatching a real tui-event shape should expose `:name' as the command event."
  (let ((nemacs-main--global-keymap (make-sparse-keymap))
        (nemacs-main--prefix-keys [])
        (seen-event nil)
        (last-command-event nil))
    (defun nemacs-main-test--seen-last-command-event ()
      (interactive)
      (setq seen-event last-command-event))
    (define-key nemacs-main--global-keymap (vector ?a)
                'nemacs-main-test--seen-last-command-event)
    (nemacs-main--dispatch-key-event
     (list :type 'key :name ?a :modifiers nil))
    (should (= ?a seen-event))
    (should (equal [] nemacs-main--prefix-keys))))

(ert-deftest nemacs-main-test/dispatch-key-event-prefix-chain ()
  "Dispatching a prefix key followed by its continuation runs the
nested command and resets the prefix vector at the end."
  (let* ((nemacs-main--global-keymap (make-sparse-keymap))
         (sub (make-sparse-keymap))
         (nemacs-main--prefix-keys [])
         (ran-cmd nil))
    (defun nemacs-main-test--prefix-cmd ()
      (interactive)
      (setq ran-cmd t))
    (define-key sub (vector ?b) 'nemacs-main-test--prefix-cmd)
    (define-key nemacs-main--global-keymap (vector ?a) sub)
    ;; First press: prefix.
    (nemacs-main--dispatch-key-event (list :type 'key :char ?a :mods nil))
    (should-not ran-cmd)
    (should (equal (vector ?a) nemacs-main--prefix-keys))
    ;; Second press: completion.
    (nemacs-main--dispatch-key-event (list :type 'key :char ?b :mods nil))
    (should ran-cmd)
    (should (equal [] nemacs-main--prefix-keys))))

;;;; J. Doc 51 Track M — quit / SIGINT wiring

(ert-deftest nemacs-main-test/track-m-install-sigint-when-builtin-fbound ()
  "When the NeLisp builtin is available, both `nemacs-main' and
`nemacs-batch-main' install the SIGINT → quit-flag handler.
On host Emacs the builtin is not bound, so the call is skipped
silently — verify the guard."
  ;; Either the builtin is missing (host Emacs) — guard is `fboundp'
  ;; so nothing breaks, or the builtin is present (nelisp driver) —
  ;; install-sigint-handler must return t.
  (cond
   ((fboundp 'install-sigint-handler)
    (should (eq t (install-sigint-handler)))
    (should (eq t (install-sigint-handler))) ; idempotent
    (when (fboundp '_sigint-handler-installed-p)
      ;; Host-side compatibility shims may expose the installer as a
      ;; no-op; the NeLisp builtin reports the installed state.
      (should (memq (_sigint-handler-installed-p) '(nil t)))))
   (t
    ;; host Emacs: guard prevents the call from blowing up
    (should-not (fboundp 'install-sigint-handler)))))

(ert-deftest nemacs-main-test/track-m-quit-flag-builtins-when-bound ()
  "The quit-flag plumbing must be callable end-to-end when the
NeLisp builtins are available.  On host Emacs (= no builtins)
this test skips the body."
  (skip-unless (and (fboundp 'set-quit-flag)
                    (fboundp 'clear-quit-flag)
                    (fboundp 'quit-flag-pending-p)))
  (clear-quit-flag)
  (should (eq nil (quit-flag-pending-p)))
  ;; Setting + clearing via the NeLisp API path: clear before next
  ;; eval boundary so the eval-time take does not raise.
  (set-quit-flag)
  (clear-quit-flag)
  (should (eq nil (quit-flag-pending-p))))

;;;; K. Doc 51 Track P/Q — SIGWINCH / SIGTSTP / SIGCONT wiring

(ert-deftest nemacs-main-test/track-p-handle-winsize-no-frame-is-noop ()
  "When the frame has not been realised, `--handle-winsize' must
not error — it is called from the event loop's first iteration
where the frame may still be nil."
  (let ((nemacs-main--frame nil))
    (should (eq nil (nemacs-main--handle-winsize)))))

(ert-deftest nemacs-main-test/track-p-handle-winsize-callable ()
  "The helper must be defined and call without error in any
combination of fboundp builtins (= host driver: builtins absent;
nelisp driver: builtins present).  We do not assert on the
side-effect because that depends on whether a real tty is attached."
  (should (fboundp 'nemacs-main--handle-winsize))
  (let ((nemacs-main--frame nil))
    (should-not (nemacs-main--handle-winsize))))

(ert-deftest nemacs-main-test/track-q-handle-sigcont-callable ()
  "Same shape as track-p — verifies the helper is defined and
no-op-safe under the host driver where the builtins are absent."
  (should (fboundp 'nemacs-main--handle-sigcont))
  (let ((nemacs-main--frame nil))
    (should-not (nemacs-main--handle-sigcont))))

(ert-deftest nemacs-main-test/track-pq-builtin-roundtrip-when-bound ()
  "When the NeLisp builtins are available (= nelisp driver), the
install + take builtins must be callable end-to-end."
  (skip-unless (and (fboundp 'install-winsize-handler)
                    (fboundp 'install-jobctrl-handlers)
                    (fboundp 'terminal-take-winsize-changed)
                    (fboundp 'terminal-take-sigcont)))
  (should (eq t (install-winsize-handler)))
  (should (eq t (install-jobctrl-handlers)))
  ;; Drain twice — second call must be nil (= no real signal arrived).
  (terminal-take-winsize-changed)
  (should (eq nil (terminal-take-winsize-changed)))
  (terminal-take-sigcont)
  (should (eq nil (terminal-take-sigcont))))

(ert-deftest nemacs-main-test/publish-nelisp-tui-sigcont-over-stock-subr ()
  "The NeLisp startup bridge must replace GNU's unsupported native subr."
  (let ((emacs-tui-event--terminal-sigcont-p t)
        (original (symbol-function 'terminal-take-sigcont)))
    (unwind-protect
        (progn
          (fset 'nelisp--arena-dump-image-stream (lambda (&rest _) nil))
          (fset 'terminal-take-sigcont (lambda () 'unsupported-native))
          (nemacs-main--publish-nelisp-tui-providers)
          (should (eq t (terminal-take-sigcont)))
          (should-not (terminal-take-sigcont)))
      (fset 'terminal-take-sigcont original)
      (fmakunbound 'nelisp--arena-dump-image-stream))))

;;;; L. Doc 51 Track A — self-insert + canvas render

(ert-deftest nemacs-main-test/track-a-init-keymap-binds-printable ()
  "After `nemacs-main--init-keymap', ASCII printable chars should
resolve to `self-insert-command' through `lookup-key'."
  (skip-unless (fboundp 'self-insert-command))
  ;; Force a fresh keymap so we don't see leftover state.
  (setq nemacs-main--global-keymap nil)
  (nemacs-main--init-keymap)
  (should (eq 'self-insert-command
              (lookup-key nemacs-main--global-keymap (vector ?a))))
  (should (eq 'self-insert-command
              (lookup-key nemacs-main--global-keymap (vector ?Z))))
  (should (eq 'self-insert-command
              (lookup-key nemacs-main--global-keymap (vector ?\s)))))

(ert-deftest nemacs-main-test/track-a-init-keymap-binds-ret ()
  (skip-unless (fboundp 'newline))
  (setq nemacs-main--global-keymap nil)
  (nemacs-main--init-keymap)
  (should (eq 'newline
              (lookup-key nemacs-main--global-keymap (vector 13)))))

(ert-deftest nemacs-main-test/track-a-init-keymap-keeps-kill-keys ()
  "Track A binds printable chars but the existing kill / quit
bindings must still resolve."
  (setq nemacs-main--global-keymap nil)
  (nemacs-main--init-keymap)
  ;; C-x C-c = vector with control bit on x and c.
  (let ((vec (kbd "C-x C-c")))
    (should (commandp (lookup-key nemacs-main--global-keymap vec)))
    (should-not (symbolp (lookup-key nemacs-main--global-keymap vec)))))

;;;; M. Doc 51 Track B — motion + delete commands

(ert-deftest nemacs-main-test/track-b-motion-bindings ()
  "C-f / C-b / C-n / C-p / C-a / C-e all map to their canonical
substrate commands after init-keymap."
  (skip-unless (fboundp 'forward-char))
  (setq nemacs-main--global-keymap nil)
  (nemacs-main--init-keymap)
  (should (eq 'forward-char       (lookup-key nemacs-main--global-keymap (kbd "C-f"))))
  (should (eq 'backward-char      (lookup-key nemacs-main--global-keymap (kbd "C-b"))))
  (should (eq 'next-line          (lookup-key nemacs-main--global-keymap (kbd "C-n"))))
  (should (eq 'previous-line      (lookup-key nemacs-main--global-keymap (kbd "C-p"))))
  (should (eq 'beginning-of-line  (lookup-key nemacs-main--global-keymap (kbd "C-a"))))
  (should (eq 'end-of-line        (lookup-key nemacs-main--global-keymap (kbd "C-e")))))

(ert-deftest nemacs-main-test/track-b-delete-bindings ()
  (skip-unless (fboundp 'delete-char))
  (setq nemacs-main--global-keymap nil)
  (nemacs-main--init-keymap)
  (should (eq 'delete-char           (lookup-key nemacs-main--global-keymap (kbd "C-d"))))
  (should (eq 'kill-line             (lookup-key nemacs-main--global-keymap (kbd "C-k"))))
  (should (eq 'delete-backward-char  (lookup-key nemacs-main--global-keymap (vector 127))))
  (should (eq 'delete-backward-char  (nemacs-main--lookup-single-key 127))))

(ert-deftest nemacs-main-test/track-u-arrow-key-bindings ()
  "Arrow-key symbols (= what `emacs-tui-event' decodes ESC[A..D into)
must dispatch to the canonical motion commands after init-keymap."
  (skip-unless (fboundp 'forward-char))
  (setq nemacs-main--global-keymap nil)
  (nemacs-main--init-keymap)
  (should (eq 'previous-line  (lookup-key nemacs-main--global-keymap (vector 'up))))
  (should (eq 'next-line      (lookup-key nemacs-main--global-keymap (vector 'down))))
  (should (eq 'forward-char   (lookup-key nemacs-main--global-keymap (vector 'right))))
  (should (eq 'backward-char  (lookup-key nemacs-main--global-keymap (vector 'left)))))

(ert-deftest nemacs-main-test/track-v-window-bindings ()
  "C-x 0/1/2/3/o map to the canonical window commands after init-keymap."
  (skip-unless (fboundp 'split-window-below))
  (setq nemacs-main--global-keymap nil)
  (nemacs-main--init-keymap)
  (should (eq 'split-window-below
              (lookup-key nemacs-main--global-keymap (kbd "C-x 2"))))
  (should (eq 'split-window-right
              (lookup-key nemacs-main--global-keymap (kbd "C-x 3"))))
  (should (eq 'delete-window
              (lookup-key nemacs-main--global-keymap (kbd "C-x 0"))))
  (should (eq 'delete-other-windows
              (lookup-key nemacs-main--global-keymap (kbd "C-x 1"))))
  (should (eq 'other-window
              (lookup-key nemacs-main--global-keymap (kbd "C-x o")))))

(ert-deftest nemacs-main-test/help-prefix-bindings ()
  "The owned map leaves C-h to GNU's `help-map' (inherited global map)."
  (setq nemacs-main--global-keymap nil)
  (nemacs-main--init-keymap)
  (should-not (lookup-key nemacs-main--global-keymap (kbd "C-h")))
  (should-not (keymapp (lookup-key nemacs-main--global-keymap [backspace]))))

(ert-deftest nemacs-main-test/track-b-key-event-name-int ()
  "When :name is the integer key code (= the real-event shape from
emacs-tui-event), `--key-event->key' must accept it the same as
the test fixtures' :char shape."
  (should (= ?x (nemacs-main--key-event->key
                 (list :type 'key :name ?x :modifiers nil)))))

(ert-deftest nemacs-main-test/track-b-key-event-name-symbol ()
  "Function keys come back as symbols (= 'backspace, 'up, 'f1).
`--key-event->key' must return the symbol so the keymap can bind
on it."
  (should (eq 'backspace
              (nemacs-main--key-event->key
               (list :type 'key :name 'backspace :modifiers nil)))))

(ert-deftest nemacs-main-test/track-b-key-event-control-modifier ()
  "Control-modified ASCII letters use Emacs `kbd' control-byte encoding
regardless of which property name held the char."
  (should (= ?\C-x
             (nemacs-main--key-event->key
              (list :type 'key :name ?x :modifiers '(control)))))
  (should (= ?\C-x
             (nemacs-main--key-event->key
              (list :type 'key :char ?x :mods '(control))))))

(ert-deftest nemacs-main-test/track-b-key-event-meta-modifier ()
  "Meta-modified events use the standard keymap integer bit."
  (should (= (logior ?x nemacs-main--meta-modifier-mask)
             (nemacs-main--key-event->key
              (list :type 'key :name ?x :modifiers '(meta)))))
  (should (= (logior ?\C-x
                     nemacs-main--meta-modifier-mask)
             (nemacs-main--key-event->key
              (list :type 'key :name ?x :modifiers '(control meta))))))

;;;; N. Doc 51 Track C — find-file / save-buffer

(ert-deftest nemacs-main-test/track-c-cx-prefix-keys-bound ()
  "Common C-x daily-driver keys resolve to distinct local callbacks.
Regression check: an earlier `?\\s' lex bug made `kbd' produce
single-element vectors, collapsing all three onto whatever was
last defined."
  (setq nemacs-main--global-keymap nil)
  (nemacs-main--init-keymap)
  (dolist (key '("C-x C-c" "C-x C-f" "C-x C-s" "C-x b"
                 "C-x k" "C-x C-b"))
    (let ((command (lookup-key nemacs-main--global-keymap (kbd key))))
      (should (functionp command))
      (should (commandp command))
      (should-not (symbolp command))))
  (dolist (key (list (vector (logior nemacs-main--meta-modifier-mask ?x))
                     (vector (logior nemacs-main--meta-modifier-mask ?!))))
    (let ((command (lookup-key nemacs-main--global-keymap key)))
      (should (functionp command))
      (should (commandp command))
      (should-not (symbolp command)))))

(ert-deftest nemacs-main-test/tui-implementation-callbacks-are-not-commands ()
  (dolist (name '(nemacs-main-describe-key-interactive
                  nemacs-main-dired-interactive
                  nemacs-main-execute-extended-command
                  nemacs-main-find-file-interactive
                  nemacs-main-info-file-interactive
                  nemacs-main-info-interactive
                  nemacs-main-info-next-interactive
                  nemacs-main-info-prev-interactive
                  nemacs-main-info-up-interactive
                  nemacs-main-kill
                  nemacs-main-kill-buffer-interactive
                  nemacs-main-list-buffers-interactive
                  nemacs-main-query-replace-interactive
                  nemacs-main-save-buffer-interactive
                  nemacs-main-shell-command-interactive
                  nemacs-main-switch-to-buffer-interactive))
    (should-not (interactive-form name))
    (should-not (commandp name)))
  (dolist (name '(save-buffers-kill-terminal find-file save-buffer
                  switch-to-buffer kill-buffer list-buffers
                  execute-extended-command shell-command))
    (should (commandp name))))

(ert-deftest nemacs-main-test/track-c-find-file-interactive-defined ()
  (should (fboundp 'nemacs-main-find-file-interactive))
  (should (fboundp 'nemacs-main-save-buffer-interactive))
  (should (fboundp 'nemacs-main-switch-to-buffer-interactive))
  (should (fboundp 'nemacs-main-list-buffers-interactive))
  (should (fboundp 'nemacs-main-kill-buffer-interactive))
  (should (fboundp 'nemacs-main-execute-extended-command)))

(ert-deftest nemacs-main-test/track-c-read-line-blocking-defined ()
  (should (fboundp 'nemacs-main--read-line-blocking)))

(ert-deftest nemacs-main-test/track-c-read-line-blocking-raw-stdin-edits ()
  "The prompt reader accepts printable input, backspace, and RET."
  (let ((bytes (list ?a ?b 127 ?c 13)))
    (cl-letf (((symbol-function 'read-stdin-byte-available)
               (lambda (&optional _timeout-ms)
                 (pop bytes))))
      (should (equal "ac" (nemacs-main--read-line-blocking "Find file: ")))
      (should-not bytes))))

(ert-deftest nemacs-main-test/read-line-blocking-raw-stdin-utf8-octets-ignored ()
  "Raw stdin without a decoded TUI route keeps treating input as bytes."
  (let ((bytes (list ?a #xc3 #xa9 ?b 13))
        (nemacs-main--event-handle nil))
    (cl-letf (((symbol-function 'read-stdin-byte-available)
               (lambda (&optional _timeout-ms) (pop bytes))))
      (should (equal "ab" (nemacs-main--read-line-blocking "Find file: ")))
      (should-not bytes))))

(ert-deftest nemacs-main-test/track-c-read-line-blocking-event-handle-fallback ()
  "The prompt reader can consume the prepared TUI event parser path."
  (let* ((bytes (list ?x ?y ?\C-m))
         (emacs-tui-event-input-fn (lambda () (pop bytes)))
         (h (emacs-tui-event-init))
         (nemacs-main--event-handle h)
         (real-fboundp (symbol-function 'fboundp)))
    (unwind-protect
        (cl-letf (((symbol-function 'fboundp)
                   (lambda (sym)
                     (if (eq sym 'read-stdin-byte-available)
                         nil
                       (funcall real-fboundp sym)))))
          (should (equal "xy" (nemacs-main--read-line-blocking "Find file: ")))
          (should-not bytes))
      (emacs-tui-event-shutdown h))))

(ert-deftest nemacs-main-test/track-c-read-line-blocking-event-handle-cancel ()
  "C-g through the TUI event parser cancels the prompt reader."
  (let* ((bytes (list ?a ?\C-g))
         (emacs-tui-event-input-fn (lambda () (pop bytes)))
         (h (emacs-tui-event-init))
         (nemacs-main--event-handle h)
         (real-fboundp (symbol-function 'fboundp)))
    (unwind-protect
        (cl-letf (((symbol-function 'fboundp)
                   (lambda (sym)
                     (if (eq sym 'read-stdin-byte-available)
                         nil
                       (funcall real-fboundp sym)))))
          (should-not (nemacs-main--read-line-blocking "Find file: "))
          (should-not bytes))
      (emacs-tui-event-shutdown h))))

(ert-deftest nemacs-main-test/read-line-blocking-event-handle-unicode ()
  "The decoded TUI stream preserves UTF-8 code points, including split reads."
  (dolist (text '("café" "é" "日本語" "𐐷"))
    (let* ((encoded (encode-coding-string text 'utf-8 t))
           (bytes (append (string-to-list encoded) '(13)))
           (emacs-tui-event-input-fn (lambda () (pop bytes)))
           (h (emacs-tui-event-init))
           (nemacs-main--event-handle h))
      (unwind-protect
          (should (equal text
                         (nemacs-main--read-line-blocking "Find file: ")))
        (emacs-tui-event-shutdown h)))))

(ert-deftest nemacs-main-test/read-line-blocking-event-handle-modifiers-ignored ()
  "Control and modifier events remain rejected as prompt text."
  (let* ((h (emacs-tui-event-init))
         (nemacs-main--event-handle h))
    (unwind-protect
        (progn
          (emacs-tui-event-feed-bytes h (unibyte-string ?a 27 ?\[ ?1 ?\; ?3 ?C ?b 13))
          (should (equal "ab"
                         (nemacs-main--read-line-blocking "Find file: "))))
      (emacs-tui-event-shutdown h))))

(ert-deftest nemacs-main-test/track-c-find-file-selects-visited-window-buffer ()
  "C-x C-f's command path must make the TUI window display the visited buffer."
  (let ((nelisp-ec--buffers nil)
        (nelisp-ec--current-buffer nil)
        (nemacs-main--repaint-hint 'current-line))
    (unwind-protect
        (let* ((scratch (nelisp-ec-generate-new-buffer "*scratch*"))
               (visited (nelisp-ec-generate-new-buffer "note.el"))
               (w (emacs-window-selected-window)))
          (nelisp-ec-set-buffer scratch)
          (emacs-window-set-window-buffer w scratch)
          (cl-letf (((symbol-function 'nemacs-main--read-line-blocking)
                     (lambda (_prompt) "note.el"))
                    ((symbol-function 'find-file)
                     (lambda (_filename)
                       (nelisp-ec-set-buffer visited)
                       visited)))
            (should (eq (nemacs-main-find-file-interactive) visited)))
          (should (eq (emacs-window-window-buffer w) visited))
          (should-not nemacs-main--repaint-hint))
      (when (fboundp 'emacs-window-reset)
        (emacs-window-reset)))))

(ert-deftest nemacs-main-test/track-c-switch-to-buffer-updates-window ()
  "C-x b should switch both current-buffer and the selected TUI window."
  (let ((nelisp-ec--buffers nil)
        (nelisp-ec--current-buffer nil)
        (nemacs-main--repaint-hint 'current-line))
    (unwind-protect
        (let* ((alpha (nelisp-ec-generate-new-buffer "alpha"))
               (beta (nelisp-ec-generate-new-buffer "beta"))
               (w (emacs-window-selected-window)))
          (nelisp-ec-set-buffer alpha)
          (emacs-window-set-window-buffer w alpha)
          (cl-letf (((symbol-function 'nemacs-main--read-line-blocking)
                     (lambda (_prompt) "beta")))
            (should (eq (nemacs-main-switch-to-buffer-interactive) beta)))
          (should (eq (nelisp-ec-current-buffer) beta))
          (should (eq (emacs-window-window-buffer w) beta))
          (should-not nemacs-main--repaint-hint))
      (when (fboundp 'emacs-window-reset)
        (emacs-window-reset)))))

(ert-deftest nemacs-main-test/track-c-list-buffers-updates-window ()
  "C-x C-b should display the generated *Buffer List* buffer."
  (let ((nelisp-ec--buffers nil)
        (nelisp-ec--current-buffer nil)
        (nemacs-main--repaint-hint 'current-line))
    (unwind-protect
        (let* ((alpha (nelisp-ec-generate-new-buffer "alpha"))
               (w (emacs-window-selected-window))
               (emitted nil))
          (nelisp-ec-set-buffer alpha)
          (emacs-window-set-window-buffer w alpha)
          (cl-letf (((symbol-function 'nemacs-main--emit-screen-text)
                     (lambda (text) (setq emitted text))))
            (let ((out (nemacs-main-list-buffers-interactive)))
              (should (equal "*Buffer List*" (nelisp-ec-buffer-name out)))
              (should (eq (nelisp-ec-current-buffer) out))
              (should (eq (emacs-window-window-buffer w) out))
              (should (= (emacs-window-window-start w)
                         (nelisp-ec-with-current-buffer out
                           (nelisp-ec-point-min))))
              (should (string-match-p "^name[[:space:]]+size[[:space:]]+mode[[:space:]]+file$"
                                      emitted))
              (should-not nemacs-main--repaint-hint))))
      (when (fboundp 'emacs-window-reset)
        (emacs-window-reset)))))

(ert-deftest nemacs-main-test/track-c-kill-buffer-retargets-window ()
  "C-x k should kill the selected buffer and leave the window live."
  (let ((nelisp-ec--buffers nil)
        (nelisp-ec--current-buffer nil)
        (nemacs-main--repaint-hint 'current-line))
    (unwind-protect
        (let* ((alpha (nelisp-ec-generate-new-buffer "alpha"))
               (beta (nelisp-ec-generate-new-buffer "beta"))
               (w (emacs-window-selected-window)))
          (nelisp-ec-set-buffer alpha)
          (emacs-window-set-window-buffer w alpha)
          (cl-letf (((symbol-function 'nemacs-main--read-line-blocking)
                     (lambda (_prompt) "")))
            (should (eq t (nemacs-main-kill-buffer-interactive))))
          (should-not (memq alpha (emacs-buffer-buffer-list)))
          (should (eq (nelisp-ec-current-buffer) beta))
          (should (eq (emacs-window-window-buffer w) beta))
          (should-not nemacs-main--repaint-hint))
      (when (fboundp 'emacs-window-reset)
        (emacs-window-reset)))))

(defvar nemacs-main-test--mx-ran nil)

(defun nemacs-main-test--mx-command ()
  "Test command for the TUI M-x path."
  (interactive)
  (setq nemacs-main-test--mx-ran t)
  'mx-ran)

(ert-deftest nemacs-main-test/track-c-mx-dispatches-meta-x-command ()
  "ESC+x / M-x binds the local interactive TUI callback."
  (let ((nemacs-main--global-keymap nil)
        (nemacs-main--prefix-keys []))
    (nemacs-main--init-keymap)
    (let ((command (lookup-key nemacs-main--global-keymap
                              (vector (logior nemacs-main--meta-modifier-mask ?x)))))
      (should (functionp command))
      (should (commandp command))
      (should-not (eq command (symbol-function 'execute-extended-command))))
    (should (equal [] nemacs-main--prefix-keys))))

(ert-deftest nemacs-main-test/standalone-load-preserves-gnu-execute-extended-command ()
  (let* ((source (locate-library "nemacs-main"))
         (function (symbol-function 'execute-extended-command))
         (arguments (help-function-arglist 'execute-extended-command t))
         (old-repr (and (fboundp 'nelisp--repr)
                        (symbol-function 'nelisp--repr)))
         (nemacs-main--tui-heap-prepared-p t))
    (unwind-protect
        (progn
          (fset 'nelisp--repr (lambda (&rest _) nil))
          (load source nil 'nomessage)
          (should (eq function (symbol-function 'execute-extended-command)))
          (should (equal arguments
                         (help-function-arglist 'execute-extended-command t))))
      (if old-repr
          (fset 'nelisp--repr old-repr)
        (when (fboundp 'nelisp--repr) (fmakunbound 'nelisp--repr))))))

(ert-deftest nemacs-main-test/local-keymap-callbacks-follow-tui-dispatch-path ()
  (let ((nemacs-main--global-keymap nil)
        (nemacs-main--prefix-keys [])
        calls)
    (nemacs-main--init-keymap)
    (cl-letf (((symbol-function 'nemacs-main-kill)
               (lambda (&optional arg) (push (cons 'quit arg) calls)))
              ((symbol-function 'nemacs-main-find-file-interactive)
               (lambda () (push 'find-file calls)))
              ((symbol-function 'nemacs-main-save-buffer-interactive)
               (lambda () (push 'save-buffer calls)))
              ((symbol-function 'nemacs-main-switch-to-buffer-interactive)
               (lambda () (push 'switch-to-buffer calls)))
              ((symbol-function 'nemacs-main-list-buffers-interactive)
               (lambda () (push 'list-buffers calls)))
              ((symbol-function 'nemacs-main-kill-buffer-interactive)
               (lambda () (push 'kill-buffer calls)))
              ((symbol-function 'nemacs-main-execute-extended-command)
               (lambda (&optional prefixarg)
                 (push (cons 'extended prefixarg) calls)))
              ((symbol-function 'nemacs-main-shell-command-interactive)
               (lambda () (push 'shell-command calls)))
              ((symbol-function 'command-execute)
               (lambda (command &rest _)
                 (call-interactively command)))
              ((symbol-function 'nemacs-main--sync-selected-window-buffer)
               (lambda (&rest _) nil))
              ((symbol-function 'nemacs-main--sync-selected-window-point)
               (lambda (&rest _) nil)))
      (dolist (key '("C-x C-f" "C-x C-s" "C-x b" "C-x C-b" "C-x k"
                     "M-x" "M-!" "C-x C-c"))
        (setq nemacs-main--prefix-keys [])
        (dolist (event (append (kbd key) nil))
          (nemacs-main--dispatch-key-code event)))
      (should (equal '(find-file save-buffer switch-to-buffer list-buffers
                                   kill-buffer (extended) shell-command
                                   (quit . :interactive))
                     (nreverse calls)))
      (should (equal [] nemacs-main--prefix-keys)))))

(ert-deftest nemacs-main-test/track-c-mx-dired-uses-tui-prompt ()
  "M-x dired should read its directory through the TUI prompt path."
    (let ((prompts nil)
        (context nil)
        (command nil)
        (target nil))
    (cl-letf (((symbol-function 'nemacs-main--read-line-blocking)
               (lambda (prompt)
                 (push prompt prompts)
                 "/tmp"))
              ((symbol-function 'emacs-dired-min-gui-set-context)
               (lambda (&rest plist)
                 (setq context plist)
                 plist))
              ((symbol-function 'emacs-dired-min-gui-current-context-command)
               (lambda (cmd where)
                 (setq command cmd
                       target where)
                 "*Dired*")))
      (should (equal "*Dired*" (nemacs-main--run-mx 'dired)))
      (should (equal (plist-get context :directory) "/tmp"))
      (should (equal (plist-get context :status) "ok"))
      (should (equal command 'dired))
      (should (equal target "same"))
      (should (member "Dired (directory): " prompts)))))

(ert-deftest nemacs-main-test/track-c-describe-function-uses-shared-help ()
  "TUI describe-function should route through the shared Help bridge."
  (let ((prompts nil)
        (command nil)
        (arg nil))
    (cl-letf (((symbol-function 'nemacs-main--read-line-blocking)
               (lambda (prompt)
                 (push prompt prompts)
                 "forward-char"))
              ((symbol-function 'emacs-help-gui-current-context-command)
               (lambda (cmd &optional _static-command)
                 (setq command cmd
                       arg emacs-help-gui-arg)
                 "*Help*")))
      (nemacs-main--install-tui-gui-adapters)
      (should (equal "*Help*"
                     (emacs-help-gui-describe-function-prompt-command)))
      (should (eq 'describe-function command))
      (should (equal "forward-char" arg))
      (should (member "Describe function: " prompts)))))

(ert-deftest nemacs-main-test/track-c-describe-variable-uses-shared-help ()
  "TUI describe-variable should route through the shared Help bridge."
  (let ((prompts nil)
        (command nil)
        (arg nil))
    (cl-letf (((symbol-function 'nemacs-main--read-line-blocking)
               (lambda (prompt)
                 (push prompt prompts)
                 "buffer-file-name"))
              ((symbol-function 'emacs-help-gui-current-context-command)
               (lambda (cmd &optional _static-command)
                 (setq command cmd
                       arg emacs-help-gui-arg)
                 "*Help*")))
      (nemacs-main--install-tui-gui-adapters)
      (should (equal "*Help*"
                     (emacs-help-gui-describe-variable-prompt-command)))
      (should (eq 'describe-variable command))
      (should (equal "buffer-file-name" arg))
      (should (member "Describe variable: " prompts)))))

(ert-deftest nemacs-main-test/track-c-mx-describe-help-uses-direct-tui-wrapper ()
  "M-x help commands run GNU's own help-fns/apropos commands, unwrapped."
  (dolist (command '(describe-function describe-variable describe-bindings
                     describe-key apropos apropos-command apropos-documentation))
    (should-not (assq command nemacs-main--mx-handlers))))

(ert-deftest nemacs-main-test/track-c-shell-command-uses-shared-lightweight-output ()
  "M-x shell-command should render through the shared shell-command helper."
  (let ((prompts nil)
        (emitted nil)
        (buffered nil))
    (cl-letf (((symbol-function 'nemacs-main--read-line-blocking)
               (lambda (prompt)
                 (push prompt prompts)
                 "printf tui-ok"))
              ((symbol-function 'nemacs-main--emit-screen-text)
               (lambda (text) (setq emitted text)))
              ((symbol-function 'nemacs-main--display-text-buffer)
               (lambda (name text)
                 (setq buffered (list name text))
                 name)))
      (should (equal "*Shell Output*" (nemacs-main-shell-command-interactive)))
      (should (equal "tui-ok" emitted))
      (should (equal '("*Shell Output*" "tui-ok") buffered))
      (should (member "Shell command: " prompts)))))

(ert-deftest nemacs-main-test/track-m-dispatch-quit-keeps-session ()
  "When a key-bound command signals `quit', the dispatch handler
catches it, shows \"Quit\" and clears the prefix, as GNU's command
loop does: C-g aborts the command, never the session."
  (let* ((nemacs-main--global-keymap (make-sparse-keymap))
         (nemacs-main--prefix-keys [])
         (nemacs-main--quit-flag nil))
    (defun nemacs-main-test--quit-cmd ()
      (interactive)
      (signal 'quit nil))
    (define-key nemacs-main--global-keymap (vector 7) ; ASCII C-g
                'nemacs-main-test--quit-cmd)
    ;; Press C-g (= byte 7).  The command signals quit; the
    ;; dispatch handler's (quit ...) clause must convert it.
    (let ((messages nil))
      (cl-letf (((symbol-function 'message)
                 (lambda (fmt &rest args)
                   (when fmt (push (apply #'format fmt args) messages)))))
        (nemacs-main--dispatch-key-event (list :type 'key :char 7 :mods nil)))
      (should-not nemacs-main--quit-flag)
      (should (member "Quit" messages)))
    (should (equal [] nemacs-main--prefix-keys))))

(ert-deftest nemacs-main-test/dispatch-key-syncs-window-point-after-command ()
  "Commands that move buffer point should update the selected window cache."
  (let ((nelisp-ec--buffers nil)
        (nelisp-ec--current-buffer nil)
        (nemacs-main--global-keymap (make-sparse-keymap))
        (nemacs-main--prefix-keys []))
    (unwind-protect
        (let* ((buf (nelisp-ec-generate-new-buffer "*scratch*"))
               (w (emacs-window-selected-window)))
          (nelisp-ec-set-buffer buf)
          (nelisp-ec-insert "x")
          (nelisp-ec-goto-char 1)
          (emacs-window-set-window-buffer w buf)
          (defun nemacs-main-test--move-point-command ()
            (interactive)
            (nelisp-ec-goto-char 2))
          (define-key nemacs-main--global-keymap (vector ?a)
                      'nemacs-main-test--move-point-command)
          (should (= 1 (emacs-window-window-point w)))
          (nemacs-main--dispatch-key-event
           (list :type 'key :name ?a :modifiers nil))
          (should (= 2 (nelisp-ec-point)))
          (should (= 2 (emacs-window-window-point w))))
      (when (fboundp 'emacs-window-reset)
        (emacs-window-reset)))))

(ert-deftest nemacs-main-test/dispatch-key-syncs-window-buffer-after-command ()
  "Commands that switch current buffer should update the selected window."
  (let ((nelisp-ec--buffers nil)
        (nelisp-ec--current-buffer nil)
        (nemacs-main--global-keymap (make-sparse-keymap))
        (nemacs-main--prefix-keys [])
        (nemacs-main--repaint-hint 'current-line))
    (unwind-protect
        (let* ((scratch (nelisp-ec-generate-new-buffer "*scratch*"))
               (visited (nelisp-ec-generate-new-buffer "visited"))
               (w (emacs-window-selected-window)))
          (nelisp-ec-set-buffer scratch)
          (emacs-window-set-window-buffer w scratch)
          (defun nemacs-main-test--switch-buffer-command ()
            (interactive)
            (nelisp-ec-set-buffer visited)
            (nelisp-ec-goto-char 1))
          (define-key nemacs-main--global-keymap (vector ?f)
                      'nemacs-main-test--switch-buffer-command)
          (nemacs-main--dispatch-key-event
           (list :type 'key :name ?f :modifiers nil))
          (should (eq (emacs-window-window-buffer w) visited))
          (should (= 1 (emacs-window-window-point w)))
          (should-not nemacs-main--repaint-hint))
      (when (fboundp 'emacs-window-reset)
        (emacs-window-reset)))))

(ert-deftest nemacs-main-test/dispatch-printable-self-insert-sets-current-line-repaint-hint ()
  "Printable self-insert should bypass command-execute and hint repaint."
  (let ((nemacs-main--global-keymap (make-sparse-keymap))
        (nemacs-main--prefix-keys [])
        (nemacs-main--repaint-hint nil)
        (nemacs-main--insert-repaint-hint (vector 'insert-char 0 1 1))
        (inserted nil)
        (undo nil)
        (dirty nil)
        (point 1)
        (point-calls 0)
        (fast-insert-calls 0))
    (cl-letf (((symbol-function 'self-insert-command)
               (lambda (&rest _)
                 (error "self-insert-command should be inlined")))
              ((symbol-function 'command-execute)
               (lambda (&rest _)
                 (error "command-execute should not run")))
              ((symbol-function 'lookup-key)
               (lambda (&rest _)
                 (error "lookup-key should not run for single-key dispatch")))
              ((symbol-function 'keymapp)
               (lambda (&rest _)
                 (error "keymapp should not run for printable direct dispatch")))
              ((symbol-function 'nelisp-ec-point)
               (lambda ()
                 (setq point-calls (1+ point-calls))
                 point))
              ((symbol-function 'nelisp-ec-insert-char-code-fast)
               (lambda (ch)
                 (setq fast-insert-calls (1+ fast-insert-calls)
                       inserted (string ch)
                       point (1+ point))
                 point))
              ((symbol-function 'nelisp-ec-insert)
               (lambda (s)
                 (error "nelisp-ec-insert should not run, got %S" s)))
              ((symbol-function 'emacs-undo-record-insert)
               (lambda (beg end)
                 (setq undo (list beg end))))
              ((symbol-function 'emacs-font-lock-mark-dirty-region)
               (lambda (beg end)
                 (setq dirty (list beg end)))))
      (define-key nemacs-main--global-keymap (vector ?a)
                  'self-insert-command)
      (nemacs-main--dispatch-key-event
       (list :type 'key :name ?a :modifiers nil))
      (should (equal inserted "a"))
      (should (equal undo '(1 2)))
      (should (equal dirty '(1 2)))
      (should (eq nemacs-main--repaint-hint
                  nemacs-main--insert-repaint-hint))
      (should (nemacs-main--insert-repaint-hint-p nemacs-main--repaint-hint))
      (should (equal (append nemacs-main--repaint-hint nil)
                     (list 'insert-char ?a 1 2)))
      (should (eq 'self-insert-command
                  emacs-command-loop--last-command))
      (should (= point-calls 0))
      (should (= fast-insert-calls 1)))))

(ert-deftest nemacs-main-test/dispatch-key-event-accepts-integer-fast-path ()
  "Plain integer key events avoid plist decoding before self-insert."
  (let ((nemacs-main--global-keymap (make-sparse-keymap))
        (nemacs-main--prefix-keys [])
        (nemacs-main--repaint-hint nil)
        (nemacs-main--insert-repaint-hint (vector 'insert-char 0 1 1))
        (point 1)
        (inserted nil))
    (cl-letf (((symbol-function 'nelisp-ec-insert-char-code-fast)
               (lambda (ch)
                 (setq inserted ch
                       point (1+ point))
                 point))
              ((symbol-function 'nelisp-ec-point)
               (lambda () point))
              ((symbol-function 'emacs-undo-record-insert)
               (lambda (&rest _) nil))
              ((symbol-function 'emacs-font-lock-mark-dirty-region)
               (lambda (&rest _) nil)))
      (define-key nemacs-main--global-keymap (vector ?a)
                  'self-insert-command)
      (nemacs-main--rebuild-single-key-cache nemacs-main--global-keymap)
      (nemacs-main--dispatch-key-event ?a)
      (should (= inserted ?a))
      (should (equal (append nemacs-main--repaint-hint nil)
                     (list 'insert-char ?a 1 2))))))

(ert-deftest nemacs-main-test/drain-once-consumes-printable-byte-fast-path ()
  "The event loop can consume printable stdin bytes without key plists."
  (let* ((bytes (list ?a))
         (emacs-tui-event-input-fn (lambda () (pop bytes)))
         (h (emacs-tui-event-init))
         (nemacs-main--event-handle h)
         (nemacs-main--backend nil)
         (nemacs-main--global-keymap (make-sparse-keymap))
         (nemacs-main--prefix-keys [])
         (nemacs-main--repaint-hint nil)
         (nemacs-main--insert-repaint-hint (vector 'insert-char 0 1 1))
         (point 1)
         (inserted nil))
    (unwind-protect
        (cl-letf (((symbol-function 'emacs-tui-event-poll)
                   (lambda (&rest _)
                     (error "plist poll should not run for printable byte")))
                  ((symbol-function 'nelisp-ec-insert-char-code-fast)
                   (lambda (ch)
                     (setq inserted ch
                           point (1+ point))
                     point))
                  ((symbol-function 'nelisp-ec-point)
                   (lambda () point))
                  ((symbol-function 'emacs-undo-record-insert)
                   (lambda (&rest _) nil))
                  ((symbol-function 'emacs-font-lock-mark-dirty-region)
                   (lambda (&rest _) nil)))
          (define-key nemacs-main--global-keymap (vector ?a)
                      'self-insert-command)
          (nemacs-main--rebuild-single-key-cache nemacs-main--global-keymap)
          (should (nemacs-main--drain-once 0))
          (should (= inserted ?a))
          (should-not bytes)
          (should (equal (append nemacs-main--repaint-hint nil)
                         (list 'insert-char ?a 1 2))))
      (emacs-tui-event-shutdown h))))

(ert-deftest nemacs-main-test/track-x-fullscreen-helpers-defined ()
  "Track X (2026-05-04): alt-screen entry / exit helpers exist."
  (should (fboundp 'nemacs-main--enter-fullscreen))
  (should (fboundp 'nemacs-main--leave-fullscreen)))

(ert-deftest nemacs-main-test/track-x-enter-fullscreen-uses-backend ()
  "Track X — `--enter-fullscreen' calls the backend's
`enter-alt-screen' (= flips alt-screen-p) when a backend + frame are
realised, and tolerates the absence of `terminal-current-winsize'."
  (let ((bk (emacs-tui-backend-init)))
    (let* ((nemacs-main--backend bk)
           (nemacs-main--frame
            (emacs-tui-backend-frame-create bk "test"))
           (emacs-tui-backend-output-fn
            (lambda (_s) nil))) ;; swallow emits
      (nemacs-main--enter-fullscreen)
      (should (eq t (emacs-tui-backend-handle-alt-screen-p bk)))
      (nemacs-main--leave-fullscreen)
      (should (eq nil (emacs-tui-backend-handle-alt-screen-p bk))))))

(ert-deftest nemacs-main-test/track-x-fullscreen-noop-without-backend ()
  "Track X — helpers do not error when no backend is set."
  (let ((nemacs-main--backend nil)
        (nemacs-main--frame nil))
    (should-not (nemacs-main--enter-fullscreen))
    (should-not (nemacs-main--leave-fullscreen))))

(ert-deftest nemacs-main-test/s22-image-preload-creates-no-terminal-handles ()
  (nemacs-main-test--fresh-runner
    (cl-letf (((symbol-function 'emacs-init-load-tui-core-features)
               (lambda () nil))
              ((symbol-function 'emacs-tui-backend-init)
               (lambda (&rest _) (error "Image preload created terminal state"))))
      (nemacs-main--prepare-tui-features)
      (should nemacs-main--tui-features-loaded-p)
      (should-not nemacs-main--backend)
      (should-not nemacs-main--frame)
      (should-not nemacs-main--redisplay)
      (should-not nemacs-main--event-handle)
      (should-not nemacs-main--tui-state-prepared-p))))

(ert-deftest nemacs-main-test/image-heap-collection-is-retained-without-terminal-state ()
  "Image preparation must settle GC without installing live terminal objects."
  (nemacs-main-test--fresh-runner
    (let ((collections 0))
      (cl-letf (((symbol-function 'nelisp--repr) (lambda (_object) nil))
                ((symbol-function 'garbage-collect)
                 (lambda (&rest _) (setq collections (1+ collections))))
                ((symbol-function 'emacs-init-load-tui-core-features)
                 (lambda () (error "Heap cleanup loaded TUI features")))
                ((symbol-function 'emacs-tui-backend-init)
                 (lambda (&rest _) (error "Heap cleanup created terminal state"))))
        (nemacs-main--prepare-image-heap)
        (should nemacs-main--tui-heap-prepared-p)
        ;; Restoring this flag avoids paying bootstrap GC again at startup.
        (nemacs-main--prepare-image-heap)
        (should (= collections 1))
        (should-not nemacs-main--tui-features-loaded-p)
        (should-not nemacs-main--backend)
        (should-not nemacs-main--frame)
        (should-not nemacs-main--redisplay)
        (should-not nemacs-main--event-handle)))))

(provide 'nemacs-main-test)

;;; nemacs-main-test.el ends here
