;;; emacs-faces-builtins.el --- Unprefixed face bridges  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 zawatton + Claude

;; This file is part of nelisp-emacs.

;;; Commentary:

;; Doc 51 Track F (2026-05-03) — Layer 2.
;;
;; Bridges the Emacs unprefixed face API to the substrate in
;; `emacs-faces.el' (which sits on top of `emacs-redisplay's
;; existing face registry).  Function definitions use a host-aware
;; install gate: host Emacs keeps its faces.el implementation, while
;; standalone NeLisp overwrites bootstrap stubs with the real face
;; substrate.
;;
;; Bridged today (γ-stage MVP):
;;
;;   - Functions: facep / make-face / face-attribute /
;;     set-face-attribute / face-foreground / face-background /
;;     set-face-foreground / set-face-background / face-list /
;;     load-theme / enable-theme / disable-theme / provide-theme /
;;     custom-theme-set-faces / custom-theme-set-variables /
;;     custom-theme-enabled-p
;;   - Macros: defface / deftheme
;;
;; Deferred to later γ phases:
;;   - face-spec-set-2 (= display-class precedence resolution)
;;   - face-remap, frame-parameter-driven attribute fallback
;;   - X-resource fallback

;; Shim audit 2026-09-29: intentionally shadows native NeLisp definitions -- faces use the nemacs face registry.
;;; Code:

(require 'emacs-faces)

(defun emacs-faces-builtins--invalidate-redisplay-face-cache (&rest _args)
  "Invalidate cached face resolution after a public face API mutation."
  (when (fboundp 'emacs-redisplay-face-cache-clear)
    (emacs-redisplay-face-cache-clear)))

(defun emacs-faces-builtins--install-cache-invalidation-advice ()
  "Advise public face-spec and remapping mutators when they are available."
  (dolist (function '(set-face-attribute set-face-foreground
                      set-face-background face-spec-set
                      custom-theme-set-faces enable-theme disable-theme
                      load-theme
                      face-remap-add-relative face-remap-remove-relative
                      face-remap-reset-base face-remap-set-base))
    (when (and (fboundp function) (fboundp 'advice-add)
               (or (not (fboundp 'advice-member-p))
                   (not (advice-member-p
                         #'emacs-faces-builtins--invalidate-redisplay-face-cache
                         function))))
      (advice-add function :after
                  #'emacs-faces-builtins--invalidate-redisplay-face-cache))))

(emacs-faces-builtins--install-cache-invalidation-advice)
(with-eval-after-load 'faces
  (emacs-faces-builtins--install-cache-invalidation-advice))
(with-eval-after-load 'face-remap
  (emacs-faces-builtins--install-cache-invalidation-advice))

;;;; --- predicates / lifecycle ----------------------------------------

(defun emacs-faces-builtins--install-function-p (symbol)
  "Return non-nil when SYMBOL should be installed as an unprefixed bridge."
  (or (not (boundp 'emacs-version))
      (get symbol 'emacs-stub-bulk)
      (not (fboundp symbol))))

(when (emacs-faces-builtins--install-function-p 'facep)
  (defalias 'facep #'emacs-faces-facep))

(when (emacs-faces-builtins--install-function-p 'make-face)
  (defalias 'make-face #'emacs-faces-make-face))

;;;; --- attribute accessors -------------------------------------------

(when (emacs-faces-builtins--install-function-p 'face-attribute)
  (defalias 'face-attribute #'emacs-faces-attribute))

(when (emacs-faces-builtins--install-function-p 'set-face-attribute)
  (defalias 'set-face-attribute #'emacs-faces-set-attribute))

(when (emacs-faces-builtins--install-function-p 'face-foreground)
  (defalias 'face-foreground #'emacs-faces-foreground))

(when (emacs-faces-builtins--install-function-p 'face-background)
  (defalias 'face-background #'emacs-faces-background))

(when (emacs-faces-builtins--install-function-p 'set-face-foreground)
  (defalias 'set-face-foreground #'emacs-faces-set-foreground))

(when (emacs-faces-builtins--install-function-p 'set-face-background)
  (defalias 'set-face-background #'emacs-faces-set-background))

;;;; --- enumeration ---------------------------------------------------

(when (emacs-faces-builtins--install-function-p 'face-list)
  (defalias 'face-list #'emacs-faces-list))

;;;; --- Custom theme bridges ---------------------------------------------

(dolist (pair '((custom-theme-name-valid-p . custom-theme-name-valid-p)
                (custom-make-theme-feature . custom-make-theme-feature)
                (custom-declare-theme . custom-declare-theme)
                (custom-theme-p . custom-theme-p)
                (custom-theme-enabled-p . custom-theme-enabled-p)
                (custom-check-theme . custom-check-theme)
                (provide-theme . provide-theme)
                (custom-theme--load-path . custom-theme--load-path)
                (custom-available-themes . custom-available-themes)
                (custom-theme-set-faces . custom-theme-set-faces)
                (custom-set-faces . custom-set-faces)
                (custom-theme-set-variables . custom-theme-set-variables)
                (custom-set-variables . custom-set-variables)
                (enable-theme . enable-theme)
                (disable-theme . disable-theme)
                (load-theme . load-theme)))
  (let ((symbol (car pair))
        (target (cdr pair)))
    ;; Each pair names the function emacs-faces.el already defines under
    ;; the GNU name.  Aliasing a symbol to itself would create a
    ;; cyclic function indirection whenever a bulk stub marker is left on
    ;; the symbol, so only install a genuinely different target.
    (when (and (not (eq symbol target))
               (emacs-faces-builtins--install-function-p symbol))
      (defalias symbol target))))

;; Public mutators above are bridged here; install their cache invalidation
;; advice after the aliases exist as well as after optional face libraries load.
(emacs-faces-builtins--install-cache-invalidation-advice)

;;;; --- defface macro -------------------------------------------------

(when (emacs-faces-builtins--install-function-p 'defface)
  (defmacro defface (name spec doc &rest opts)
    "Track F bridge: delegate to `custom-declare-face'."
    `(custom-declare-face ',name ,spec ,doc ,@opts)))

(when (emacs-faces-builtins--install-function-p 'deftheme)
  (defmacro deftheme (theme &optional doc &rest properties)
    "Standalone bridge: delegate to `custom-declare-theme'."
    (declare (doc-string 2) (indent 1))
    `(custom-declare-theme ',theme
                           ',(custom-make-theme-feature theme)
                           ,doc
                           ',properties)))

(provide 'emacs-faces-builtins)

;;; emacs-faces-builtins.el ends here
