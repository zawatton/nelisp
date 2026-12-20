;;; emacs-window-builtins-test.el --- ERT tests for emacs-window-builtins  -*- lexical-binding: t; -*-

;;; Commentary:

;; Tests for the Layer 2 Emacs window.c builtin bridge.  Under batch
;; host Emacs the host C builtins remain active (= the bridge's
;; `unless (fboundp ...)' gate keeps them) so the substrate-direct
;; `emacs-window-*' API is used for semantic assertions; bridge-shape
;; assertions verify featurep + fboundp parity.

;;; Code:

(require 'ert)
(require 'emacs-window-builtins)
(require 'cl-lib)

(defmacro emacs-window-builtins-test--with-fresh-world (&rest body)
  "Run BODY against a clean prefixed-window root."
  (declare (indent 0) (debug (body)))
  `(progn
     (emacs-window-reset)
     (unwind-protect
         (progn ,@body)
       (emacs-window-reset))))

;;;; A. Load cleanly

(ert-deftest emacs-window-builtins-test/require-loads-cleanly ()
  (should (featurep 'emacs-window-builtins))
  (should (featurep 'emacs-window))
  (dolist (sym '(selected-window windowp window-live-p window-valid-p
                 frame-selected-window window-list
                 window-buffer set-window-buffer))
    (should (fboundp sym))))

(ert-deftest emacs-window-builtins-test/install-p-uses-function-cell ()
  "Standalone gates must not trust `fboundp' when the function cell is empty."
  (let ((original-fboundp (symbol-function 'fboundp)))
    (cl-letf (((symbol-function 'fboundp)
               (lambda (symbol)
                 (or (eq symbol 'emacs-window-builtins-test--missing)
                     (funcall original-fboundp symbol)))))
      (should (emacs-window-builtins--install-function-p
               'emacs-window-builtins-test--missing)))))

;;;; T96 -- bridge must override a stub that already looks "live"
;;
;; T87/T89 found that `emacs-stub.el' installs several window.c names
;; (`selected-window', `windowp', `window-live-p', `window-list',
;; `frame-selected-window', `set-window-buffer', `window-buffer') as
;; individual, untagged `(unless (fboundp ...))' stubs, and
;; `emacs-stub-bulk.el''s bulk dolist installs many more (`next-window',
;; `window-height', `window-start', `select-window', `display-buffer',
;; `recenter', `scroll-up' etc) -- both load before this file in the
;; standalone bootstrap.  The old gate only asked
;; `emacs-window-builtins--function-cell-live-p', which is true for any
;; already-fboundp, non-erroring function -- true for those stubs too --
;; so it silently kept the stub instead of installing the real bridge.
;; `install-p-uses-function-cell' above only proves the gate installs
;; when the cell is genuinely empty; it does not reproduce the actual
;; defect, which requires the cell to already look live.  This test
;; reproduces that exact shape and pins the fix: on standalone
;; (`nl-write-file' fboundp), the gate must return non-nil even when the
;; target symbol already has a perfectly callable function cell.

(ert-deftest emacs-window-builtins-test/install-p-overrides-already-live-stub-on-standalone ()
  "On standalone, the bridge must win even over an already-`fboundp',
non-erroring stub (the actual `emacs-stub.el'/`emacs-stub-bulk.el' shape)."
  (fset 'emacs-window-builtins-test--already-live-stub (lambda (&rest _) nil))
  (unwind-protect
      (let ((original-fboundp (symbol-function 'fboundp)))
        ;; Sanity: without the standalone marker, an already-live cell
        ;; is left alone (matches real host behavior and the
        ;; pre-T96-fix standalone behavior this test guards against).
        (should-not (emacs-window-builtins--install-function-p
                     'emacs-window-builtins-test--already-live-stub))
        (cl-letf (((symbol-function 'fboundp)
                   (lambda (symbol)
                     (or (eq symbol 'nl-write-file)
                         (funcall original-fboundp symbol)))))
          (should (emacs-window-builtins--install-function-p
                   'emacs-window-builtins-test--already-live-stub))))
    (fmakunbound 'emacs-window-builtins-test--already-live-stub)))

(ert-deftest emacs-window-builtins-test/bridge-overwrites-standalone-stubs-in-source ()
  "Every window.c bridge name is gated by `--install-function-p', and the
gate itself carries the NeLisp-only standalone marker so a name already
claimed by an `emacs-stub.el'/`emacs-stub-bulk.el' stub still gets
overridden on standalone (see the override test above)."
  (should (fboundp 'emacs-window-builtins--install-function-p))
  (let* ((file (locate-library "emacs-window-builtins"))
         (file (if (and file (string-match-p "\\.elc\\'" file))
                   (substring file 0 (- (length file) 1))
                 file)))
    (should (and file (file-exists-p file)))
    (with-temp-buffer
      (insert-file-contents file)
      (goto-char (point-min))
      (should (search-forward "(defun emacs-window-builtins--install-function-p" nil t))
      (goto-char (point-min))
      (should (search-forward "(fboundp 'nl-write-file)" nil t))
      (goto-char (point-min))
      (should (search-forward "(fboundp 'nelisp--write-stdout-bytes)" nil t))
      (dolist (sym '(balance-windows current-window-configuration delete-other-windows
                     delete-window delete-windows-on display-buffer
                     frame-selected-window get-buffer-window get-buffer-window-list
                     next-window one-window-p other-window
                     pop-to-buffer pop-to-buffer-same-window pos-visible-in-window-p
                     previous-window quit-window recenter
                     scroll-down scroll-down-command scroll-up
                     scroll-up-command selected-window select-window
                     set-window-buffer set-window-configuration set-window-next-buffers
                     set-window-parameter set-window-point set-window-prev-buffers
                     set-window-start split-window split-window-below
                     split-window-horizontally split-window-right split-window-vertically
                     switch-to-buffer-other-window temp-buffer-window-setup temp-buffer-window-show
                     window-body-height window-body-width window-buffer
                     window-configuration-p window-end window-height
                     window-list window-list-1 window-live-p
                     window-max-chars-per-line window-next-buffers windowp
                     window-parameter window-point window-prev-buffers
                     window-start window-valid-p window-width))
        (goto-char (point-min))
        (should (search-forward
                 (format "(when (emacs-window-builtins--install-function-p '%s)" sym)
                 nil t))))))

;;;; B. Substrate-direct: selected-window is windowp

(ert-deftest emacs-window-builtins-test/prefixed-selected-window-is-windowp ()
  (emacs-window-builtins-test--with-fresh-world
    (should (emacs-window-windowp (emacs-window-selected-window)))))

(ert-deftest emacs-window-builtins-test/prefixed-window-live-p-tracks-delete ()
  (emacs-window-builtins-test--with-fresh-world
    (let* ((w1 (emacs-window-selected-window))
           (w2 (emacs-window-split-window-vertically)))
      (should (emacs-window-window-live-p w1))
      (should (emacs-window-window-live-p w2))
      (emacs-window-delete-window w2)
      (should (emacs-window-window-live-p w1))
      (should-not (emacs-window-window-live-p w2))
      (should-not (emacs-window-window-valid-p w2)))))

(ert-deftest emacs-window-builtins-test/prefixed-frame-selected-window-follows-selection ()
  (emacs-window-builtins-test--with-fresh-world
    (let ((w1 (emacs-window-selected-window))
          (w2 (emacs-window-split-window-vertically)))
      (should (eq w1 (emacs-window-frame-selected-window)))
      (emacs-window-select-window w2)
      (should (eq w2 (emacs-window-frame-selected-window 'ignored-frame))))))

;;;; C. Substrate-direct: window-list returns at least one window

(ert-deftest emacs-window-builtins-test/prefixed-window-list-non-empty ()
  (emacs-window-builtins-test--with-fresh-world
    (let ((wl (emacs-window-window-list)))
      (should (consp wl))
      (dolist (w wl)
        (should (emacs-window-windowp w))))))

;;;; D. Substrate-direct: window-buffer accessor

(ert-deftest emacs-window-builtins-test/prefixed-window-buffer-returns-buffer-or-nil ()
  (emacs-window-builtins-test--with-fresh-world
    (let* ((w (emacs-window-selected-window))
           (b (emacs-window-window-buffer w)))
      ;; Both native and compatibility buffers are valid window owners.
      (should (or (bufferp b) (null b)
                  (recordp b)
                  (vectorp b))))))

;;;; E. Substrate-direct: set-window-buffer updates window-buffer

(ert-deftest emacs-window-builtins-test/set-window-buffer-roundtrip-via-prefixed ()
  (emacs-window-builtins-test--with-fresh-world
    (let ((w (emacs-window-selected-window))
          (buf (nelisp-ec-generate-new-buffer "scratch-bridge")))
      (emacs-window-set-window-buffer w buf)
      (should (eq buf (emacs-window-window-buffer w))))))

;;;; F. Bridge wiring: defalias chain points at prefixed impl

(ert-deftest emacs-window-builtins-test/bridge-defalias-targets-prefixed ()
  ;; Under host Emacs the host's C builtin wins, so we only check the
  ;; bridge module itself produced fboundp results — the actual chain
  ;; is exercised by standalone NeLisp's load.  Smoke-test the prefixed
  ;; impls are present.
  (should (fboundp 'emacs-window-windowp))
  (should (fboundp 'emacs-window-window-live-p))
  (should (fboundp 'emacs-window-window-valid-p))
  (should (fboundp 'emacs-window-frame-selected-window))
  (should (fboundp 'emacs-window-window-list))
  (should (fboundp 'emacs-window-window-buffer))
  (should (fboundp 'emacs-window-set-window-buffer))
  (should (fboundp 'emacs-window-selected-window)))

(ert-deftest emacs-window-builtins-test/window-configuration-bridges ()
  (should (fboundp 'emacs-window-configuration-p))
  (should (fboundp 'emacs-window-current-window-configuration))
  (should (fboundp 'emacs-window-set-window-configuration)))

;;;; G. Idempotence

(ert-deftest emacs-window-builtins-test/require-is-idempotent ()
  (let ((before-selected-window (symbol-function 'selected-window))
        (before-windowp         (symbol-function 'windowp))
        (before-window-live-p   (symbol-function 'window-live-p))
        (before-frame-selected  (symbol-function 'frame-selected-window))
        (before-window-buffer   (symbol-function 'window-buffer)))
    (require 'emacs-window-builtins)
    (should (eq before-selected-window (symbol-function 'selected-window)))
    (should (eq before-windowp         (symbol-function 'windowp)))
    (should (eq before-window-live-p   (symbol-function 'window-live-p)))
    (should (eq before-frame-selected  (symbol-function 'frame-selected-window)))
    (should (eq before-window-buffer   (symbol-function 'window-buffer)))))

;;;; H. Track V (2026-05-04) — split / select / delete bridges + other-window

(ert-deftest emacs-window-builtins-test/track-v-prefixed-fboundp ()
  "All prefixed implementations Track V relies on are present."
  (dolist (sym '(emacs-window-split-window
                 emacs-window-split-window-vertically
                 emacs-window-split-window-horizontally
                 emacs-window-delete-window
                 emacs-window-delete-other-windows
                 emacs-window-one-window-p
                 emacs-window-balance-windows
                 emacs-window-select-window
                 emacs-window-next-window
                 emacs-window-previous-window
                 emacs-window-other-window-impl))
    (should (fboundp sym))))

(ert-deftest emacs-window-builtins-test/track-v-other-window-rotates-selection ()
  "`other-window-impl' rotates the selected window through every leaf."
  (emacs-window-builtins-test--with-fresh-world
    ;; Two-pane vertical split → 2 leaves.
    (emacs-window-split-window-vertically)
    (let* ((leaves (emacs-window--all-leaves))
           (n      (length leaves)))
      (should (= 2 n))
      (let ((start (emacs-window-selected-window)))
        ;; one step → different leaf
        (emacs-window-other-window-impl 1)
        (should-not (eq start (emacs-window-selected-window)))
        ;; one more step (wrap) → back to start
        (emacs-window-other-window-impl 1)
        (should (eq start (emacs-window-selected-window)))))))

(ert-deftest emacs-window-builtins-test/track-v-other-window-negative-walks-back ()
  "Negative COUNT walks `previous-window'."
  (emacs-window-builtins-test--with-fresh-world
    (emacs-window-split-window-vertically)
    (emacs-window-split-window-horizontally) ; now 3 leaves
    (let ((start (emacs-window-selected-window)))
      (emacs-window-other-window-impl -1)
      (let ((prev (emacs-window-selected-window)))
        (should-not (eq start prev))
        ;; +1 step from prev should land back on start.
        (emacs-window-other-window-impl 1)
        (should (eq start (emacs-window-selected-window)))))))

(ert-deftest emacs-window-builtins-test/track-v-split-then-delete-restores-singleton ()
  "After split + delete-other-windows the tree is a single leaf again."
  (emacs-window-builtins-test--with-fresh-world
    (emacs-window-split-window-vertically)
    (emacs-window-split-window-horizontally)
    (should (>= (length (emacs-window--all-leaves)) 3))
    (emacs-window-delete-other-windows)
    (should (= 1 (length (emacs-window--all-leaves))))
    (should (eq (emacs-window-selected-window)
                (car (emacs-window--all-leaves))))))

;;;; Doc 51 Track X audit — keymap-bound window cmds have interactive form

(defun emacs-window-builtins-test--read-defun (file marker)
  "Return the source of the form starting at MARKER (a regexp) in FILE."
  (with-temp-buffer
    (insert-file-contents file)
    (goto-char (point-min))
    (when (re-search-forward marker nil t)
      (let* ((form-start (match-beginning 0))
             (form-end (save-excursion
                         (goto-char form-start)
                         (forward-sexp)
                         (point))))
        (buffer-substring form-start form-end)))))

(ert-deftest emacs-window-builtins-test/keymap-bound-cmd-shape-audit ()
  "Doc 51 Track X (2026-05-04) audit: window commands bound in
`nemacs-main-keymap' (= split-window-below / split-window-right /
delete-window / delete-other-windows) must be wrapper polyfills with
`(interactive ...)' so `call-interactively' produces a well-formed
arg list under keymap dispatch.

The previous `(defalias FOO #'emacs-window-FOO)' shape inherited
no interactive form from the underlying `emacs-window-*' helper, so
prefix-arg paths (`C-u 10 C-x 2' etc) silently dropped their arg."
  (let* ((file (locate-library "emacs-window-builtins"))
         (file (if (and file (string-match-p "\\.elc\\'" file))
                   (concat (substring file 0 (- (length file) 1)))
                 file)))
    (should (and file (file-exists-p file)))
    (dolist (spec '(("(when (emacs-window-builtins--install-function-p 'split-window-below)"
                     "split-window-below (&optional size)" "P")
                    ("(when (emacs-window-builtins--install-function-p 'split-window-right)"
                     "split-window-right (&optional size)" "P")
                    ("(when (emacs-window-builtins--install-function-p 'delete-window)"
                     "delete-window (&optional window)" "")
                    ("(when (emacs-window-builtins--install-function-p 'delete-other-windows)"
                     "delete-other-windows (&optional window)" "")))
      (let ((s (emacs-window-builtins-test--read-defun file (nth 0 spec))))
        (should s)
        (should (string-match-p (regexp-quote (nth 1 spec)) s))
        (should (string-match-p
                 (concat "(interactive"
                         (if (equal (nth 2 spec) "")
                             ")"
                           (concat " \"" (nth 2 spec) "\")")))
                 s))))))

;;;; T87 -- temp-buffer-window-setup / temp-buffer-window-show
;;
;; Supporting functions for `with-current-buffer-window' /
;; `with-temp-buffer-window' (see `emacs-parity-shims-test.el' for the
;; macros themselves).  Under host Emacs these names are already real
;; `window.el' functions, so -- same reasoning as the macro tests --
;; each test extracts the actual `(defun NAME ...)' body out of the
;; source file under a private name and exercises that directly.

(ert-deftest emacs-window-builtins-test/temp-buffer-window-setup-show-guards-present ()
  (let* ((file (locate-library "emacs-window-builtins"))
         (file (if (and file (string-match-p "\\.elc\\'" file))
                   (substring file 0 (- (length file) 1))
                 file)))
    (should (and file (file-exists-p file)))
    (with-temp-buffer
      (insert-file-contents file)
      (dolist (sym '(temp-buffer-window-setup temp-buffer-window-show))
        (goto-char (point-min))
        (should (search-forward
                 (format "(when (emacs-window-builtins--install-function-p '%s)" sym)
                 nil t))))))

(defun emacs-window-builtins-test--extract-defun (name)
  "Read the `(defun NAME ...)' form out of emacs-window-builtins.el,
renamed to a private uninterned symbol.  Returns (RENAMED-SYMBOL . FORM)."
  (let* ((file (locate-library "emacs-window-builtins"))
         (file (if (and file (string-match-p "\\.elc\\'" file))
                   (substring file 0 (- (length file) 1))
                 file)))
    (should (and file (file-exists-p file)))
    (with-temp-buffer
      (insert-file-contents file)
      (goto-char (point-min))
      (should (re-search-forward (format "(defun %s " (regexp-quote name)) nil t))
      (goto-char (match-beginning 0))
      (let* ((start (point))
             (end (progn (forward-sexp) (point)))
             (form (read (buffer-substring-no-properties start end)))
             (renamed (make-symbol (format "emacs-window-builtins-test--%s" name))))
        (setcar (cdr form) renamed)
        (cons renamed form)))))

(ert-deftest emacs-window-builtins-test/temp-buffer-window-setup-behavior ()
  (let* ((extracted (emacs-window-builtins-test--extract-defun "temp-buffer-window-setup"))
         (sym (car extracted)))
    (eval (cdr extracted) t)
    (unwind-protect
        (progn
          (with-current-buffer (get-buffer-create "*t87-tbws*")
            (insert "stale content")
            (setq buffer-read-only t))
          (let ((buf (funcall sym "*t87-tbws*")))
            (should (bufferp buf))
            (should (eq buf (get-buffer "*t87-tbws*")))
            (with-current-buffer buf
              (should (= (point-min) (point-max))) ; erased
              (should-not buffer-read-only))))
      (when (get-buffer "*t87-tbws*") (kill-buffer "*t87-tbws*")))))

(ert-deftest emacs-window-builtins-test/temp-buffer-window-show-behavior ()
  (let* ((extracted (emacs-window-builtins-test--extract-defun "temp-buffer-window-show"))
         (sym (car extracted)))
    (eval (cdr extracted) t)
    (unwind-protect
        (let ((buf (get-buffer-create "*t87-tbwshow*")))
          (with-current-buffer buf (insert "content"))
          (let ((window (funcall sym buf nil)))
            (should (windowp window))
            (should (eq buf (window-buffer window)))
            (with-current-buffer buf
              (should buffer-read-only)
              (should-not (buffer-modified-p)))))
      (when (get-buffer "*t87-tbwshow*") (kill-buffer "*t87-tbwshow*")))))

(defvar nelisp-gui-frontend--xcb)

(defun emacs-window-builtins-test--call-with-gui-rows (width function)
  "Call FUNCTION with a GUI window of WIDTH columns showing the current buffer."
  (require 'emacs-redisplay)
  (let ((noninteractive nil)
        (nelisp-gui-frontend--xcb (make-vector 8 0))
        (window (emacs-window-selected-window))
        (buffer (current-buffer)))
    (cl-letf (((symbol-function 'window-buffer) (lambda (&rest _) buffer))
              ((symbol-function 'emacs-window-window-buffer) (lambda (&rest _) buffer))
              ((symbol-function 'emacs-window-window-width) (lambda (&rest _) width)))
      (funcall function window))))

(defun emacs-window-builtins-test--check-row-motion (rows window)
  "Check motion in WINDOW from every row of ROWS, the expected row starts."
  (dotimes (from (length rows))
    (dotimes (to (length rows))
      (should (equal (cons (nth to rows) (- to from))
                     (emacs-window-builtins--gui-row-motion
                      (nth from rows) (- to from) window))))))

(ert-deftest emacs-window-builtins-test-gui-row-motion-counts-wrapped-rows ()
  "The row starts and end positions are those GNU Emacs 31.1 gave at 80 columns."
  (with-temp-buffer
    (insert "short\n" (make-string 200 ?a) "\nnext\n" (make-string 170 ?b) "\nend\n")
    (emacs-window-builtins-test--call-with-gui-rows
     80
     (lambda (window)
       (emacs-window-builtins-test--check-row-motion
        '(1 7 87 167 208 213 293 373 384 388) window)
       (should (equal '(87 . 0) (emacs-window-builtins--gui-row-motion 92 0 window)))
       (should (equal '(388 . 1) (emacs-window-builtins--gui-row-motion 384 3 window)))
       (should (equal '(1 . -1) (emacs-window-builtins--gui-row-motion 7 -3 window)))))))

(ert-deftest emacs-window-builtins-test-gui-row-motion-skips-folded-lines ()
  "Hidden lines take no row, in motion and when point is centred."
  (with-temp-buffer
    (dotimes (i 200) (insert (format "%03d line\n" i)))
    (setq buffer-invisibility-spec '((o . t)))
    (dotimes (i 20)
      (let ((start (1+ (* i 90))))
        (put-text-property (+ start 8) (+ start 89) 'invisible 'o)))
    (emacs-window-builtins-test--call-with-gui-rows
     80
     (lambda (window)
       (emacs-window-builtins-test--check-row-motion
        (append (number-sequence 1 1711 90) '(1801)) window)
       (should (= 901 (emacs-window-builtins--visible-line-start 950)))
       (should (= 20 (emacs-window-builtins--gui-screen-row 1 1801 window 30)))
       (should (= 901 (emacs-redisplay--centered-start window 1801 20)))))))

(ert-deftest emacs-window-builtins-test-scroll-lays-out-rows-once ()
  "A scroll command lays out its rows once and lands on the expected rows."
  (with-temp-buffer
    (dotimes (i 60)
      (insert (format "%03d " i) (make-string (if (= 0 (% i 3)) 100 20) ?a) "\n"))
    (emacs-window-builtins-test--call-with-gui-rows
     80
     (lambda (window)
       (let* ((rows (car (emacs-window-builtins--gui-rows window 1 60)))
              (layout (symbol-function 'emacs-redisplay--screen-row-starts))
              (calls 0))
         (cl-letf (((symbol-function 'emacs-redisplay--screen-row-starts)
                    (lambda (&rest args) (setq calls (1+ calls)) (apply layout args))))
           (dolist (case '((0 0 3 0 3 3) (0 10 3 0 3 10) (4 6 5 2 9 11) (0 19 1 0 1 19)))
             (pcase-let ((`(,top ,at ,amount ,margin ,new-top ,new-at) case))
               (setf (emacs-window-start window) (nth top rows))
               (goto-char (nth at rows))
               (setq calls 0)
               (emacs-window-builtins--scroll-with-margin window amount 20 margin nil)
               (should (= (nth new-top rows) (emacs-window-start window)))
               (should (= (nth new-at rows) (point)))
               (should (= 1 calls))))
           (should-not emacs-window-builtins--shared-rows)))))))

(ert-deftest emacs-window-builtins-test-centered-start-at-buffer-end ()
  "Point at the end of wrapped text is centred as GNU Emacs 31.1 does it."
  (with-temp-buffer
    (dotimes (i 200)
      (insert (format "%03d line\n" i))
      (when (= 0 (% i 3)) (insert (make-string 190 ?w) "\n")))
    (emacs-window-builtins-test--call-with-gui-rows
     80
     (lambda (window)
       (dolist (case '((20 . 14180) (21 . 14171) (22 . 14171) (25 . 14153)))
         (should (= (cdr case) (emacs-redisplay--centered-start
                                window (point-max) (car case)))))))))

(defvar nelisp-gui-pango-line-height)

(ert-deftest emacs-window-builtins-test-centered-start-measures-fallback-rows ()
  "Rows with CJK fallback glyphs are taller, so fewer fit above the middle."
  (with-temp-buffer
    (dotimes (i 300) (insert (format "%03d 日\n" i)))
    (emacs-window-builtins-test--call-with-gui-rows
     80
     (lambda (window)
       (let ((nelisp-gui-pango-line-height 18))
         (cl-letf (((symbol-function 'emacs-redisplay--gui-rows-p) (lambda (_) t))
                   ((symbol-function 'emacs-window-builtins--row-height-with-family) #'ignore)
                   ((symbol-function 'nelisp-gui-pango--layout-font-metrics) #'ignore)
                   ((symbol-function 'emacs-redisplay--fallback-row-height)
                    (lambda (_start _end) 23)))
           ;; Rows above point as GNU Emacs 31.1 shows them.
           (dolist (case '((20 . 8) (25 . 10) (28 . 11) (30 . 12) (34 . 14)))
             (should (= (- (point-max) (* 6 (cdr case)))
                        (emacs-redisplay--centered-start
                         window (point-max) (car case)))))))))))

(ert-deftest emacs-window-builtins-test-visible-lines-count-empty-lines ()
  "Without hidden text, visible lines are the lines `forward-line' counts.
A fold takes no line, whichever way it is crossed."
  (require 'emacs-redisplay)
  (with-temp-buffer
    (dotimes (i 40)
      (insert (make-string (* 9 (% i 4)) ?a) (if (= i 20) (make-string 2500 ?b) "") "\n"))
    (dolist (line '(0 1 2 17 21 39 40))
      (goto-char (point-min))
      (forward-line line)
      (let ((start (point)))
        (dolist (count '(-50 -21 -5 -4 -3 -2 -1 1 2 3 4 5 21 50))
          (goto-char start)
          (forward-line count)
          (should (= (point) (emacs-redisplay--move-by-visible-lines
                              (current-buffer) start count)))))))
  (with-temp-buffer
    (insert "a\n\n\nhead\nhidden\n\nhidden\n\nb\n")
    (setq buffer-invisibility-spec '((o . t)))
    ;; From the end of "head" to the end of the last hidden line.
    (put-text-property 9 24 'invisible 'o)
    (let ((starts '(1 3 4 5 25 26 28)))
      (dotimes (from (length starts))
        (dotimes (to (length starts))
          (unless (= from to)
            (should (= (nth to starts)
                       (emacs-redisplay--move-by-visible-lines
                        (current-buffer) (nth from starts) (- to from))))))))))

(ert-deftest emacs-window-builtins-test-fontify-end-after-unfolding ()
  "Text that was folded at the last paint is fontified only as far as it shows."
  (with-temp-buffer
    (dotimes (i 500) (insert (format "%03d line of text\n" i)))
    (setq buffer-invisibility-spec '((o . t)))
    (emacs-window-builtins-test--call-with-gui-rows
     80
     (lambda (window)
       (cl-letf (((symbol-function 'emacs-window-window-height) (lambda (&rest _) 20)))
         ;; Lines 10 to 399 are folded: the window shows lines 400 to 409.
         (put-text-property 171 6801 'invisible 'o)
         (should (= 6971 (emacs-redisplay--fontify-window-end
                          window (current-buffer) 1 6971)))
         ;; Opened: twenty lines of seventeen characters fit.
         (remove-text-properties 171 6801 '(invisible nil))
         (should (= 341 (emacs-redisplay--fontify-window-end
                         window (current-buffer) 1 6971)))
         (should (= 300 (emacs-redisplay--fontify-window-end
                         window (current-buffer) 1 300))))))))

(defvar nelisp-gui-frontend--redisplay)
(defvar nelisp-gui-pango-cell-width)
(defvar emacs-redisplay--current-handle)

(ert-deftest emacs-window-builtins-test-rows-use-the-painted-pixel-widths ()
  "Rows outside a paint use the widths of the last paint that fits the window."
  (with-temp-buffer
    (insert "one\ntwo\n")
    ;; Colour is drawn after layout; a bold face can change the rows.
    (overlay-put (make-overlay 1 4) 'face '(:background "red"))
    (emacs-window-builtins-test--call-with-gui-rows
     80
     (lambda (window)
       (let* ((handle (emacs-redisplay-init))
              (matrix (emacs-redisplay--ensure-matrix handle window))
              (old (make-vector 60 nil))
              (emacs-redisplay--current-handle handle)
              (nelisp-gui-frontend--redisplay handle)
              (nelisp-gui-pango-cell-width 9)
              (seen nil))
         (aset old 0 (current-buffer)) (aset old 8 80)
         (aset old 28 700) (aset old 29 'glyph) (aset old 30 11)
         (aset old 31 'left) (aset old 32 'right)
         ;; This file loads the matrix accessors late, so expand the setter late.
         (eval `(setf (emacs-redisplay-glyph-matrix-fingerprint ',matrix) ',old) t)
         (cl-letf (((symbol-function 'emacs-redisplay--source-entries-build)
                    (lambda (&rest args)
                      (setq seen (list emacs-redisplay--pixel-cell-width
                                       emacs-redisplay--pixel-row-capacity
                                       emacs-redisplay--pixel-truncation-glyph
                                       emacs-redisplay--pixel-truncation-width
                                       emacs-redisplay--pixel-left-fringe-hidden
                                       emacs-redisplay--pixel-right-fringe-hidden
                                       (nth 6 args)))
                      nil)))
           (emacs-redisplay--screen-row-starts window 1 9)
           (should (equal '(9 700 glyph 11 left right nil) seen))
           (dolist (other '((0 . another-buffer) (8 . 79) (10 . t)))
             (let ((kept (aref old (car other))))
               (aset old (car other) (cdr other))
               (emacs-redisplay--screen-row-starts window 1 9)
               (should (equal '(nil nil nil nil nil nil nil) seen))
               (aset old (car other) kept)))
           (let ((bold (make-overlay 5 8)))
             (overlay-put bold 'face 'bold)
             (emacs-redisplay--screen-row-starts window 1 9)
             (should (memq bold (nth 6 seen)))
             (delete-overlay bold))
           (let ((emacs-redisplay--pixel-cell-width 5)
                 (emacs-redisplay--pixel-row-capacity 300))
             (emacs-redisplay--screen-row-starts window 1 9)
             (should (equal '(5 300) (seq-take seen 2))))))))))

(provide 'emacs-window-builtins-test)

;;; emacs-window-builtins-test.el ends here
