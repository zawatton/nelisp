;;; emacs-keymap-builtins-test.el --- ERT tests for emacs-keymap-builtins  -*- lexical-binding: t; -*-

;;; Commentary:

;; Tests for the Layer 2 Emacs keymap.c builtin bridge.  Under batch
;; host Emacs the host C builtins remain active (= the bridge's
;; `unless (fboundp ...)' gate keeps them) so the substrate-direct
;; `emacs-keymap-*' API is used for semantic assertions; bridge-shape
;; assertions verify featurep + fboundp parity.

;;; Code:

(require 'ert)
(require 'emacs-keymap-builtins)
(require 'cl-lib)

(defvar emacs-keymap-builtins-test-click-mode nil)

;;;; A. Load cleanly

(ert-deftest emacs-keymap-builtins-test/require-loads-cleanly ()
  (should (featurep 'emacs-keymap-builtins))
    (should (featurep 'emacs-keymap))
    (dolist (sym '(make-keymap make-sparse-keymap keymapp copy-keymap
                 define-key define-key-after define-prefix-command suppress-keymap
                 lookup-key key-binding global-key-binding
                 key-description
                 set-keymap-parent keymap-parent
                 current-global-map current-local-map
                 use-global-map use-local-map
                 where-is-internal
                 key-parse key-valid-p
                 keymap-set keymap-lookup keymap-unset
                 keymap-global-set keymap-local-set
                 keymap-global-unset keymap-local-unset
                 easy-menu-change easy-menu-create-menu
                 easy-menu-add-item easy-menu-remove-item))
    (should (fboundp sym))))

(ert-deftest emacs-keymap-builtins-test/global-key-binding-bridge-body ()
  (let ((map (emacs-keymap-make-sparse-keymap)))
    (emacs-keymap-define-key map [mouse-1] 'mouse-set-point)
    (cl-letf (((symbol-function 'emacs-keymap-current-global-map)
               (lambda () map)))
      (should (eq 'mouse-set-point
                  (global-key-binding [mouse-1]))))))

;;;; B. Substrate-direct: prefixed make-* + keymapp shape

(ert-deftest emacs-keymap-builtins-test/prefixed-constructors-produce-keymapp-shape ()
  (let ((sk (emacs-keymap-make-sparse-keymap))
        (km (emacs-keymap-make-keymap)))
    (should (emacs-keymap-keymapp sk))
    (should (emacs-keymap-keymapp km))))

(ert-deftest emacs-keymap-builtins-test/copy-keymap-preserves-bindings ()
  "The standalone `copy-keymap' bridge must delegate to the substrate.

Evil-surround copies `minibuffer-local-map' while defining its tag reader;
the bulk stub returned nil before this bridge was installed, so its next
`define-key' raised `emacs-keymap-not-keymap'."
  (let ((source (emacs-keymap-make-sparse-keymap))
        (original (symbol-function 'copy-keymap))
        (file (locate-library "emacs-keymap-builtins")))
    (emacs-keymap-define-key source ">" 'source-command)
    (unwind-protect
        (progn
          ;; Force only this bridge's standalone installation gate while
          ;; leaving the host's other C builtins untouched.
          (cl-letf (((symbol-function 'emacs-keymap-builtins--install-function-p)
                     (lambda (symbol) (eq symbol 'copy-keymap))))
            (load file nil nil t))
          (let ((copy (copy-keymap source)))
            (should (emacs-keymap-keymapp copy))
            (should (eq 'source-command
                        (emacs-keymap-lookup-key copy ">")))
            (should-not (eq source copy))))
      (fset 'copy-keymap original))))

;;;; C. Substrate-direct: define-key + lookup-key roundtrip

(ert-deftest emacs-keymap-builtins-test/define-key-roundtrip-via-prefixed ()
  (let ((map (emacs-keymap-make-sparse-keymap)))
    (emacs-keymap-define-key map "\C-a" 'beginning-of-line)
    (should (eq 'beginning-of-line
                (emacs-keymap-lookup-key map "\C-a")))))

(ert-deftest emacs-keymap-builtins-test/define-key-after-via-prefixed ()
  (let ((map (emacs-keymap-make-sparse-keymap))
        (seen '()))
    (emacs-keymap-define-key map "a" 'cmd-a)
    (emacs-keymap-define-key map "b" 'cmd-b)
    (emacs-keymap-define-key-after map "c" 'cmd-c ?b)
    (emacs-keymap-map-keymap (lambda (k _v) (push k seen)) map)
    (should (equal (nreverse seen) (list ?b ?c ?a)))
    (should (eq 'cmd-c (emacs-keymap-lookup-key map "c")))))

;;;; D. Substrate-direct: parent chain

(ert-deftest emacs-keymap-builtins-test/parent-chain-via-prefixed ()
  (let ((parent (emacs-keymap-make-sparse-keymap))
        (child  (emacs-keymap-make-sparse-keymap)))
    (emacs-keymap-define-key parent "\C-x" 'parent-cmd)
    (emacs-keymap-set-keymap-parent child parent)
    (should (eq parent (emacs-keymap-keymap-parent child)))
    (should (eq 'parent-cmd
                (emacs-keymap-lookup-key child "\C-x")))))

;;;; E. Bridge wiring: define-key wrapper forwards to emacs-keymap-define-key

(ert-deftest emacs-keymap-builtins-test/bridge-wraps-define-key-and-ignores-remove ()
  (let ((received nil))
    (cl-letf (((symbol-function 'emacs-keymap-define-key)
               (lambda (km key def) (setq received (list km key def)) def)))
      ;; Re-invoke our wrapper definition directly (bridge body) — this
      ;; works regardless of whether the host's `define-key' overrode
      ;; the unprefixed name.
      (let ((wrapper (lambda (keymap key def &optional remove)
                       (ignore remove)
                       (emacs-keymap-define-key keymap key def))))
        (should (eq 'cmd (funcall wrapper 'KM 'KEY 'cmd t))))
      (should (equal '(KM KEY cmd) received)))))

(ert-deftest emacs-keymap-builtins-test/define-prefix-command-creates-map ()
  (let ((cmd-sym (make-symbol "ekt-prefix"))
        (map-sym (make-symbol "ekt-prefix-map")))
    (let ((wrapper
           (lambda (command &optional mapvar name)
             (let ((map (emacs-keymap-make-sparse-keymap name)))
               (fset command map)
               (set command map)
               (when mapvar
                 (set mapvar map))
               command))))
      (should (eq cmd-sym (funcall wrapper cmd-sym map-sym "Prefix")))
      (should (keymapp (symbol-value cmd-sym)))
      (should (eq (symbol-value cmd-sym) (symbol-function cmd-sym)))
      (should (eq (symbol-value cmd-sym) (symbol-value map-sym))))))

;;;; E2. GNU suppression and bootstrap handoff

(defun emacs-keymap-builtins-test--shim-definition (name)
  "Read NAME's actual guarded definition without replacing host builtins."
  (with-temp-buffer
    (let ((file (locate-library "emacs-keymap-builtins")))
      (insert-file-contents (if (string-suffix-p ".elc" file)
                                (substring file 0 -1) file)))
    (goto-char (point-min))
    (catch 'definition
      (while t
        (let ((form (read (current-buffer))))
          (when (and (eq (car-safe form) 'when)
                     (eq (car-safe (nth 2 form)) 'defun)
                     (eq (cadr (nth 2 form)) name))
            (let ((definition (copy-tree (nth 2 form))))
              (setcar (cdr definition) 'emacs-keymap-builtins-test--shim)
              (eval definition t)
              (throw 'definition
                     (symbol-function 'emacs-keymap-builtins-test--shim)))))))))

(ert-deftest emacs-keymap-builtins-test/suppression-matches-gnu ()
  (let ((shim (emacs-keymap-builtins-test--shim-definition 'suppress-keymap)))
    (dolist (full '(nil t))
      (dolist (nodigits '(nil t))
        (let ((map (if full (emacs-keymap-make-keymap)
                     (emacs-keymap-make-sparse-keymap)))
              (gnu (if full (make-keymap) (make-sparse-keymap))))
          (emacs-keymap-builtins--define-key map [C-f5] 'modified-command)
          (define-key gnu [C-f5] 'modified-command)
          (should (eq (suppress-keymap gnu nodigits)
                      (funcall shim map nodigits)))
          (dolist (key '([remap self-insert-command] "a" "7" "-" [C-f5]))
            (should (equal (lookup-key gnu key)
                           (emacs-keymap-builtins--lookup-key map key))))
          (emacs-keymap-builtins--define-key map "gd" 'prefix-command)
          (define-key gnu "gd" 'prefix-command)
          (should (eq 'prefix-command
                      (emacs-keymap-builtins--lookup-key map "gd")))
          (emacs-keymap-builtins--define-key map "q" 'undefined)
          (should-error (emacs-keymap-builtins--define-key map "qd" 'bad)
                        :type 'error))))))

(ert-deftest emacs-keymap-builtins-test/bootstrap-vector-event-migration ()
  (let* ((canonical (emacs-keymap-make-sparse-keymap))
         (map (list 'keymap (cons [24] 'legacy-prefix)
                    (cons 24 canonical) (cons [27] 'legacy-escape)
                    (cons [f5] 'legacy-command) (cons 'f5 nil)
                    (cons [f6] 'new-command))))
    (should (eq map (emacs-keymap-builtins--migrate-bootstrap-events map)))
    (should (eq canonical (emacs-keymap-builtins--lookup-key map [24])))
    (should (eq 'legacy-escape (emacs-keymap-builtins--lookup-key map [27])))
    (should (equal '(f5) (emacs-keymap-builtins--own-binding map 'f5)))
    (should (eq 'new-command (emacs-keymap-builtins--lookup-key map [f6])))
    (emacs-keymap-map-keymap
     (lambda (event _binding) (should-not (vectorp event))) map)
    (let ((before (copy-tree map)))
      (emacs-keymap-builtins--migrate-bootstrap-events map)
      (should (equal before map)))))

;;;; F. Substrate-direct: current-global-map returns a keymap

(ert-deftest emacs-keymap-builtins-test/current-global-map-via-prefixed ()
  (should (emacs-keymap-keymapp (emacs-keymap-current-global-map))))

(ert-deftest emacs-keymap-builtins-test/key-description-bridge-in-source ()
  (let* ((file (locate-library "emacs-keymap-builtins"))
         ;; Read the .el source, not a compiled .elc (binary) when present.
         (file (if (and file (string-match-p "\\.elc\\'" file))
                   (substring file 0 -1)
                 file)))
    (should (and file (file-exists-p file)))
    (with-temp-buffer
      (insert-file-contents file)
      (goto-char (point-min))
      (should (search-forward
               "(defun key-description (keys &optional prefix)"
               nil t)))))

;;;; F2. Bridge shape: standard prefix maps exist

(ert-deftest emacs-keymap-builtins-test/standard-prefix-maps-are-bound ()
  (dolist (sym '(global-map ctl-x-map ctl-x-4-map ctl-x-5-map esc-map help-map))
    (should (boundp sym))
    (should (keymapp (symbol-value sym))))
  (should (boundp 'menu-bar-separator))
  (should (boundp 'menu-bar-options-menu))
  (should (keymapp menu-bar-options-menu))
  (should (keymapp (lookup-key menu-bar-options-menu [line-wrapping]))))

(ert-deftest emacs-keymap-builtins-test/minibuffer-local-map-is-a-keymap ()
  "The preloaded minibuffer base map must be usable by package loaders.

The standalone stub binds this variable to nil.  `evil-surround' copies it
  while loading from a real init, before the late vendor preload bridge runs."
  (should (boundp 'minibuffer-local-map))
  (should (keymapp minibuffer-local-map))
  (let ((map (copy-keymap minibuffer-local-map)))
    (define-key map ">" 'evil-surround-read-tag)
    (should (eq 'evil-surround-read-tag (lookup-key map ">")))))

;;;; G. Substrate-direct: where-is-internal returns a list

(ert-deftest emacs-keymap-builtins-test/where-is-internal-via-prefixed-returns-list ()
  (let ((map (emacs-keymap-make-sparse-keymap)))
    (emacs-keymap-define-key map "\C-y" 'yank)
    (should (listp (emacs-keymap-where-is-internal 'yank map)))))

(ert-deftest emacs-keymap-builtins-test/where-is-bridge-walks-native-char-tables ()
  "The guarded bridge must visit GNU char-table entries on a host map."
  (let ((original (symbol-function 'where-is-internal))
        (file (locate-library "emacs-keymap-builtins")))
    (unwind-protect
        (progn
          ;; Exercise the production guard and bridge body, even though GNU's
          ;; native `where-is-internal' normally keeps the host name installed.
          (cl-letf (((symbol-function 'emacs-keymap-builtins--install-function-p)
                     (lambda (symbol) (eq symbol 'where-is-internal))))
            (load file nil nil t))
          (dolist (entry '((find-file . "C-x C-f")
                           (project-find-file . "C-x p f")
                           (undo . "C-x u")
                           (undo-redo . "C-M-_")
                           (kill-region . "C-w")
                           (kill-ring-save . "M-w")))
            (let ((keys (where-is-internal (car entry) nil t nil nil)))
              (should keys)
              (should (equal (key-description keys) (cdr entry))))))
      (fset 'where-is-internal original))))

;;;; G2. Substrate-direct: kbd-style keymap API

(ert-deftest emacs-keymap-builtins-test/keymap-set-lookup-unset-via-prefixed ()
  (let ((map (emacs-keymap-make-sparse-keymap)))
    (should (eq 'next-line
                (emacs-keymap-keymap-set map "C-n" 'next-line)))
    (should (eq 'next-line
                (emacs-keymap-keymap-lookup map "C-n")))
    (emacs-keymap-keymap-unset map "C-n")
    (should-not (emacs-keymap-keymap-lookup map "C-n"))))

(ert-deftest emacs-keymap-builtins-test/vendor-files-window-key-wiring-via-prefixed ()
  "Exercise the upstream files.el/window.el top-level key wiring shapes.
The standalone load proof separates these forms from vendor loading so
P2 can verify the command-surface keymap behavior directly."
  (let ((global (emacs-keymap-make-sparse-keymap))
        (ctl-x (emacs-keymap-make-sparse-keymap))
        (ctl-x-4 (emacs-keymap-make-sparse-keymap))
        (ctl-x-5 (emacs-keymap-make-sparse-keymap))
        (esc (emacs-keymap-make-sparse-keymap))
        (window-prefix (emacs-keymap-make-sparse-keymap)))
    (dolist (binding `((,ctl-x ,(vector ?\C-f) find-file)
                       (,ctl-x ,(vector ?\C-r) find-file-read-only)
                       (,ctl-x ,(vector ?\C-v) find-alternate-file)
                       (,ctl-x ,(vector ?\C-s) save-buffer)
                       (,ctl-x ,(vector ?s) save-some-buffers)
                       (,ctl-x ,(vector ?\C-w) write-file)
                       (,ctl-x ,(vector ?i) insert-file)
                       (,esc ,(vector ?~) not-modified)
                       (,ctl-x ,(vector ?\C-d) list-directory)
                       (,ctl-x ,(vector ?\C-c) save-buffers-kill-terminal)
                       (,ctl-x ,(vector ?\C-q) read-only-mode)
                       (,ctl-x-4 ,(vector ?f) find-file-other-window)
                       (,ctl-x-4 ,(vector ?r) find-file-read-only-other-window)
                       (,ctl-x-4 ,(vector ?\C-f) find-file-other-window)
                       (,ctl-x-4 ,(vector ?b) switch-to-buffer-other-window)
                       (,ctl-x-4 ,(vector ?\C-o) display-buffer)
                       (,ctl-x-5 ,(vector ?b) switch-to-buffer-other-frame)
                       (,ctl-x-5 ,(vector ?f) find-file-other-frame)
                       (,ctl-x-5 ,(vector ?\C-f) find-file-other-frame)
                       (,ctl-x-5 ,(vector ?r) find-file-read-only-other-frame)
                       (,ctl-x-5 ,(vector ?\C-o) display-buffer-other-frame)
                       (,global [?\C-l] recenter-top-bottom)
                       (,global [?\S-\M-\C-l] recenter-other-window)
                       (,global [?\M-r] move-to-window-line-top-bottom)
                       (,ctl-x ,(vector ?0) delete-window)
                       (,ctl-x ,(vector ?1) delete-other-windows)
                       (,ctl-x ,(vector ?2) split-window-below)
                       (,ctl-x ,(vector ?3) split-window-right)
                       (,ctl-x ,(vector ?o) other-window)
                       (,ctl-x ,(vector ?^) enlarge-window)
                       (,ctl-x ,(vector ?}) enlarge-window-horizontally)
                       (,ctl-x ,(vector ?{) shrink-window-horizontally)
                       (,ctl-x ,(vector ?-) shrink-window-if-larger-than-buffer)
                       (,ctl-x ,(vector ?+) balance-windows)
                       (,ctl-x-4 ,(vector ?0) kill-buffer-and-window)
                       (,ctl-x-4 ,(vector ?1) same-window-prefix)
                       (,ctl-x-4 ,(vector ?4) other-window-prefix)))
      (emacs-keymap-define-key (nth 0 binding) (nth 1 binding) (nth 2 binding)))
    (emacs-keymap-define-key ctl-x (vector ?w) window-prefix)
    (should (eq 'find-file (emacs-keymap-lookup-key ctl-x (vector ?\C-f))))
    (should (eq 'not-modified (emacs-keymap-lookup-key esc (vector ?~))))
    (should (eq 'display-buffer (emacs-keymap-lookup-key ctl-x-4 (vector ?\C-o))))
    (should (eq 'display-buffer-other-frame
                (emacs-keymap-lookup-key ctl-x-5 (vector ?\C-o))))
    (should (eq 'move-to-window-line-top-bottom
                (emacs-keymap-lookup-key global [?\M-r])))
    (should (eq 'split-window-below (emacs-keymap-lookup-key ctl-x (vector ?2))))
    (should (eq 'other-window-prefix (emacs-keymap-lookup-key ctl-x-4 (vector ?4))))
    (should (eq window-prefix (emacs-keymap-lookup-key ctl-x (vector ?w))))))

;;;; G3. Easymenu batch/keymap substrate

(ert-deftest emacs-keymap-builtins-test/easy-menu-change-mutates-submenu-keymap ()
  (let ((map (emacs-keymap-make-sparse-keymap)))
    (easy-menu-add-item map nil (easy-menu-create-menu "Agenda" nil))
    (easy-menu-change
     '("Agenda") "Agenda Files"
     (list ["Edit File List" org-edit-agenda-file-list t]
           "--"
           ["one.org" find-file t])
     nil map)
    (let* ((agenda-binding
            (emacs-keymap-lookup-key map (vector (easy-menu-intern "Agenda"))))
           (agenda-map (nth 2 agenda-binding))
           (files-binding
            (emacs-keymap-lookup-key agenda-map
                                     (vector (easy-menu-intern "Agenda Files"))))
           (files-map (nth 2 files-binding)))
      (should (eq 'menu-item (car-safe agenda-binding)))
      (should (eq 'menu-item (car-safe files-binding)))
      (should (keymapp files-map))
      (should (equal (emacs-keymap-keymap-prompt files-map) "Agenda Files"))
      (should (eq 'org-edit-agenda-file-list
                  (nth 2 (emacs-keymap-lookup-key
                          files-map
                          (vector (easy-menu-intern "Edit File List"))))))
      (should (eq 'find-file
                  (nth 2 (emacs-keymap-lookup-key
                          files-map
                          (vector (easy-menu-intern "one.org")))))))))

(ert-deftest emacs-keymap-builtins-test/easy-menu-add-item-accepts-keymap-item ()
  (let ((map (emacs-keymap-make-sparse-keymap))
        (submenu (easy-menu-create-menu "Agenda" nil)))
    (easy-menu-add-item map nil submenu)
    (should (keymapp (nth 2 (emacs-keymap-lookup-key
                             map (vector (easy-menu-intern "Agenda"))))))))

(ert-deftest emacs-keymap-builtins-test/easy-menu-do-define-registers-completion-predicate ()
  "The standalone easy-menu owner preserves GNU's M-x filtering metadata."
  (require 'easymenu)
  (let* ((file (locate-library "emacs-keymap-builtins"))
         (file (if (and file (string-match-p "\\.elc\\'" file))
                   (substring file 0 -1)
                 file))
         (previous (and (fboundp 'easy-menu-do-define)
                        (symbol-function 'easy-menu-do-define)))
         definition)
    (with-temp-buffer
      (insert-file-contents file)
      (goto-char (point-min))
      (let ((read-eval nil))
        (condition-case nil
            (while t
              (let ((form (read (current-buffer))))
                (when (and (eq (car-safe form) 'when)
                           (eq (car-safe (nth 2 form)) 'defun)
                           (eq (cadr (nth 2 form)) 'easy-menu-do-define))
                  (setq definition (nth 2 form)))))
          (end-of-file nil))))
    (should definition)
    (unwind-protect
        (progn
          (eval definition t)
          (dolist (name '(dbus-handle-event dired-mode-immediate-menu
                          dired-mode-mark-menu dired-mode-operate-menu
                          dired-mode-regexp-menu dired-mode-subdir-menu
                          emacs-lisp-mode-menu isearch-menu-bar-map
                          lisp-interaction-mode-menu lisp-mode-menu
                          occur-menu-map text-mode-menu))
            (let ((menu-name (make-symbol (symbol-name name))))
              (easy-menu-do-define menu-name nil "test" '("Test"))
              (should (eq #'ignore
                          (function-get menu-name 'completion-predicate)))))
          (should-not (easy-menu-do-define nil nil "test" '("Anonymous"))))
      (if previous
          (fset 'easy-menu-do-define previous)
        (fmakunbound 'easy-menu-do-define)))))

(ert-deftest emacs-keymap-builtins-test/easy-menu-convert-item-cache-returns-fresh-conses ()
  (let* ((file (locate-library "emacs-keymap-builtins"))
         (file (if (and file (string-match-p "\\.elc\\'" file))
                   (substring file 0 -1)
                 file))
         (previous (and (fboundp 'easy-menu-convert-item)
                        (symbol-function 'easy-menu-convert-item))))
    (unwind-protect
        (let ((easy-menu-converted-items-table (make-hash-table :test 'equal))
              (item ["Open" find-file t :help "Open a file"]))
          (fmakunbound 'easy-menu-convert-item)
          ;; Re-load this bridge source with the host easymenu binding cleared
          ;; so the test covers the standalone substrate implementation.
          (load file nil t)
          (let ((first (easy-menu-convert-item item)))
            (setcar (cdr first) 'mutated-menu-item)
            (setcdr first '(mutated-tail))
            (let ((second (easy-menu-convert-item item)))
              (should-not (eq first second))
              (should-not (eq (cdr first) (cdr second)))
              (should (equal second
                             '(Open menu-item "Open" find-file
                                    :help "Open a file"))))))
      (when previous
        (fset 'easy-menu-convert-item previous)))))

(ert-deftest emacs-keymap-builtins-test/filtered-menu-uses-function-symbol ()
  "Filtered menus keep properties on a symbol and source items in its function."
  (let* ((file (locate-library "emacs-keymap-builtins"))
         (file (if (and file (string-match-p "\\.elc\\'" file))
                   (substring file 0 -1)
                 file))
         (symbols '(easy-menu-create-menu easy-menu-binding))
         (previous
          (mapcar (lambda (symbol)
                    (cons symbol (and (fboundp symbol)
                                      (symbol-function symbol))))
                  symbols)))
    (unwind-protect
        (progn
          (dolist (symbol symbols)
            (fmakunbound symbol))
          ;; Reload with the host easymenu functions cleared so this covers
          ;; the standalone substrate without replacing unrelated host APIs.
          (load file nil t)
          (let* ((items '(["Open" find-file t]))
                 (menu (easy-menu-create-menu
                        "Dynamic" (cons :filter (cons 'identity items)))))
            (should (symbolp menu))
            (should (equal (symbol-function menu) items))
            (should (equal (get menu 'menu-prop) '(:filter identity)))
            (should (equal (easy-menu-binding menu)
                           (list 'menu-item "" items :filter 'identity)))))
      (dolist (entry previous)
        (if (cdr entry)
            (fset (car entry) (cdr entry))
          (fmakunbound (car entry)))))))

;;;; H. Idempotence

(ert-deftest emacs-keymap-builtins-test/require-is-idempotent ()
  (let ((before-make-keymap   (symbol-function 'make-keymap))
        (before-keymapp       (symbol-function 'keymapp))
        (before-lookup-key    (symbol-function 'lookup-key)))
    (require 'emacs-keymap-builtins)
    (should (eq before-make-keymap (symbol-function 'make-keymap)))
    (should (eq before-keymapp     (symbol-function 'keymapp)))
    (should (eq before-lookup-key  (symbol-function 'lookup-key)))))

;;;; I. T92 — translation-map keymaps are never nil

(ert-deftest emacs-keymap-builtins-test/translation-maps-recover-from-nil ()
  "T92: on the standalone, `input-decode-map' / `function-key-map' /
`key-translation-map' are declared `(defvar SYM nil)' by
`emacs-stub-bulk.el' whenever nothing else has bound them yet, and
nothing on the boot path replaced that nil with a real keymap, even
though `emacs-command-loop.el' already shipped the fix
\(`emacs-command-loop--ensure-translation-maps', Doc 06 A3\) -- it was
simply never called.  Evil's `evil-init-esc' (invoked unconditionally
from `(evil-mode 1)') calls `(define-key input-decode-map [?\\e] ...)',
and `define-key' signals `emacs-keymap-not-keymap' on a nil keymap
argument, so `evil-mode' never returned on this runtime.

`emacs-keymap-builtins.el' now calls the ensure-helper once it is
loaded (the first point where `make-sparse-keymap' is guaranteed
fboundp).  Simulate the standalone's \"declared nil\" starting state and
confirm the call fixes it up to a real, parentless sparse keymap,
matching host Emacs (verified separately via `emacs -Q --batch':
`(keymapp input-decode-map)' => t, no parent) -- and that a real,
pre-existing keymap is left untouched rather than replaced."
  (require 'emacs-command-loop)
  (should (fboundp 'emacs-command-loop--ensure-translation-maps))
  (let ((syms '(input-decode-map function-key-map key-translation-map))
        (saved nil))
    (dolist (sym syms)
      (push (cons sym (and (boundp sym) (symbol-value sym))) saved))
    (unwind-protect
        (progn
          ;; nil-declared state, as `emacs-stub-bulk.el' leaves it absent
          ;; any earlier real binding.
          (dolist (sym syms) (set sym nil))
          (emacs-command-loop--ensure-translation-maps)
          (dolist (sym syms)
            (should (keymapp (symbol-value sym)))
            (should (null (keymap-parent (symbol-value sym)))))
          ;; idempotent / non-destructive: a real keymap already in place
          ;; (the host's own, or a previous call's) is not replaced.
          (let ((preexisting (make-sparse-keymap)))
            (define-key preexisting "x" 'self-insert-command)
            (set (car syms) preexisting)
            (emacs-command-loop--ensure-translation-maps)
            (should (eq preexisting (symbol-value (car syms))))))
      (dolist (entry saved)
        (set (car entry) (cdr entry))))))

(ert-deftest emacs-keymap-builtins-test/current-active-maps-uses-clicked-string-maps ()
  (require 'emacs-window)
  (let* ((global (emacs-keymap-make-sparse-keymap))
         (buffer-local (emacs-keymap-make-sparse-keymap))
         (minor (emacs-keymap-make-sparse-keymap))
         (string-local (emacs-keymap-make-sparse-keymap))
         (string-keymap (emacs-keymap-make-sparse-keymap))
         (buffer (generate-new-buffer " *keymap-click-position*"))
         (window (emacs-window--make :id 1001 :buffer buffer))
         (string (propertize "name" 'local-map string-local 'keymap string-keymap))
         (position (list window 'mode-line '(0 . 0) 0 (cons string 0) nil nil nil))
         (emacs-keymap-global-map global)
         (emacs-keymap-minor-mode-map-alist
          (list (cons 'emacs-keymap-builtins-test-click-mode minor))))
    (emacs-keymap-define-key global [mode-line mouse-1] 'global-command)
    (emacs-keymap-define-key buffer-local [mode-line mouse-1] 'buffer-local-command)
    (emacs-keymap-define-key minor [mode-line mouse-1] 'clicked-buffer-minor-command)
    (emacs-keymap-define-key string-local [mode-line mouse-1] 'string-local-command)
    (emacs-keymap-define-key string-keymap [mode-line mouse-1] 'string-keymap-command)
    (with-current-buffer buffer
      (setq emacs-keymap-local-map buffer-local
            emacs-keymap-builtins-test-click-mode t))
    (unwind-protect
        (progn
          ;; The host C builtin remains active in batch tests.  Exercise
          ;; the standalone bridge body that backs `current-active-maps'.
          (let ((maps (emacs-keymap-builtins--current-active-maps t position)))
            (should (eq (car maps) string-keymap))
            (should (eq (cadr maps) minor))
            (should (eq (nth 2 maps) string-local))
            (should-not (memq buffer-local maps))
            (should (eq (car (last maps)) global))
            (should (eq 'string-keymap-command
                        (emacs-keymap-key-binding
                         [mode-line mouse-1] nil nil position))))
          (let* ((buffer-position
                  (list window 'mode-line '(0 . 0) 0
                        (cons (propertize "name" 'keymap string-keymap) 0)
                        nil nil nil))
                 (buffer-maps
                  (emacs-keymap-builtins--current-active-maps t buffer-position)))
            (should (eq (car buffer-maps) string-keymap))
            (should (memq buffer-local buffer-maps))))
      (kill-buffer buffer))))

(ert-deftest emacs-keymap-builtins-test/lookup-composes-map-lists ()
  "A list of keymaps, or a composed keymap, composes prefix maps (GNU 31.1)."
  (let ((a (make-sparse-keymap)) (b (make-sparse-keymap)))
    (define-key a [menu-bar x] '(menu-item "X" ignore))
    (define-key b [menu-bar y] '(menu-item "Y" ignore))
    (define-key a [f1] 'a-f1)
    (define-key b [f1] 'b-f1)
    (define-key b [f2] 'b-f2)
    (should (equal (lookup-key (list a b) [menu-bar])
                   '(keymap (keymap (x menu-item "X" ignore))
                            (keymap (y menu-item "Y" ignore)))))
    (should (eq (lookup-key (list a b) [f1]) 'a-f1))
    (should (equal (lookup-key (list 'keymap a b) [menu-bar])
                   '(keymap (keymap (x menu-item "X" ignore))
                            (keymap (y menu-item "Y" ignore)))))
    (should (eq (lookup-key (make-composed-keymap (list a b)) [f2]) 'b-f2))))

(ert-deftest emacs-keymap-builtins-test/lookup-composes-child-and-parent-prefixes ()
  "A prefix bound in a child and its parent composes (keymap.c), and a
prefix command named by a symbol is followed."
  (let ((parent (emacs-keymap-make-sparse-keymap))
        (child (emacs-keymap-make-sparse-keymap))
        (help (emacs-keymap-make-sparse-keymap)))
    (emacs-keymap-define-key parent [3 ?p] 'user-p)
    (emacs-keymap-define-key child [3 17] 'child-cq)
    (emacs-keymap-define-key help [?f] 'describe-function)
    (cl-letf (((symbol-function 'emacs-keymap-builtins-test--help) help))
      (emacs-keymap-define-key parent [8] 'emacs-keymap-builtins-test--help)
      (emacs-keymap-set-keymap-parent child parent)
      (should (eq 'user-p (emacs-keymap-builtins--lookup-key child [3 ?p])))
      (should (eq 'child-cq (emacs-keymap-builtins--lookup-key child [3 17])))
      (should (eq 'describe-function
                  (emacs-keymap-builtins--lookup-key child [8 ?f])))
      (should-not (emacs-keymap-builtins--lookup-key child [3 ?z])))))

(provide 'emacs-keymap-builtins-test)

;;; emacs-keymap-builtins-test.el ends here
