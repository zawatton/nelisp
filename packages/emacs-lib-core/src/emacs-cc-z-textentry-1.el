;;; emacs-cc-z-textentry-1.el --- native entries of the text primitives -*- lexical-binding: t; -*-

;;; Commentary:

;; GNU implements these functions in C (indent.c, cmds.c, editfns.c, insdel.c,
;; textprop.c, category.c, charset.c, syntax.c, minibuf.c).  Here the ordinary
;; call of each is answered by a native entry, `nelisp--fl-NAME' (`nl_fl_w' in
;; lisp/nelisp-cc-fx-call-primitives.el).  The Lisp definition an entry
;; replaces stays its reference: the entry applies it, from the vector
;; `nelisp--fl-state', to every call it does not answer itself: overlays,
;; indirect buffers, change hooks, properties that matter to the call, and
;; wrong arguments.
;;
;; This file is the last of the C core units, by its name, so that the
;; definitions it takes over are the final ones.

;;; Code:

(defvar emacs-buffer-builtins--edit-gate)
(defvar files--undo-auto-change-definition)
(defvar files--undo-auto-timer-definition)
(defvar nelisp--command-implementation-specs)
(defvar nelisp--bytecode-lisp-providers)

(defconst emacs-cc-z-textentry-1--names
  '(current-column
    move-to-column beginning-of-line end-of-line line-beginning-position
    line-end-position insert insert-and-inherit insert-before-markers-and-inherit
    insert-char delete-region subst-char-in-region indent-to set-text-properties
    put-text-property remove-text-properties remove-list-of-text-properties
    text-property-not-all text-properties-at get-text-property char-category-set
    charset-after backward-prefix-chars minibufferp)
  "The functions with a native entry, in the order of the entry numbers from 1.")

(defun emacs-cc-z-textentry-1--undo-auto-stock-p ()
  "Return t while simple.el's two undo-auto functions are the known ones.
The native edits do what these do; compare `emacs-buffer-builtins--edit'."
  (and (eq (symbol-function 'undo-auto--undoable-change)
           files--undo-auto-change-definition)
       (eq (symbol-function 'undo-auto--boundary-ensure-timer)
           files--undo-auto-timer-definition)))

(defvar nelisp--fl-state nil
  "What the native text entries read, a vector; `nl_fl_state' lists its slots.")

(defun emacs-cc-z-textentry-1--make-state ()
  "Return a new value of `nelisp--fl-state' without previous definitions."
  (vconcat
   (vector emacs-buffer-builtins--edit-gate
           nil
           #'emacs-cc-z-textentry-1--undo-auto-stock-p
           ;; `category' is first: the property lookup asks for it by place.
           [category invisible display composition field read-only
                     modification-hooks insert-behind-hooks insert-in-front-hooks]
           'plain)
   '(default-text-properties char-property-alias-alist
     cache-long-scans emacs-cc-search-1--newline-cache tab-width ctl-arrow
     selective-display buffer-display-table standard-display-table
     char-width-table cjk-char-width-table-list indent-tabs-mode
     nelisp--tp-string-properties nelisp--tp-inherit
     nelisp--category-current-table nelisp--category-standard-table
     ascii
     parse-sexp-lookup-properties emacs-minibuffer--buffers
     nelisp-ec--current-buffer)
   (make-vector (length emacs-cc-z-textentry-1--names) nil)
   ;; signal_after_change for a change whose hooks changed what it has to do.
   (vector #'emacs-buffer-builtins--signal-after-change
           ;; Makes the marker table which the native entry needs to keep
           ;; the start of a deletion across the before hooks; the marker is
           ;; detached at once so that undo records nothing for it.
           (lambda (pos) (set-marker (copy-marker pos) nil))
           'inhibit-read-only)))

(defun emacs-cc-z-textentry-1--install ()
  "Put the native entries into the function cells of the public names.
A definition found there goes to `nelisp--fl-state' first.  An advised
name keeps its definition: the entry would pass the advice by."
  (let ((state (or nelisp--fl-state (emacs-cc-z-textentry-1--make-state)))
        (slot 25))
    (dolist (name emacs-cc-z-textentry-1--names)
      (let* ((private (intern (concat "nelisp--fl-" (symbol-name name))))
             (entry (symbol-function private))
             (old (symbol-function name))
             (provider (assq name nelisp--bytecode-lisp-providers)))
        (cond
         ((eq old entry))
         ((and (fboundp 'advice--p) (advice--p old))
          ;; Loaded again, the entry may already be under the advice.
          (unless (eq (advice--cd*r old) entry)
            (aset state slot (advice--cd*r old))))
         (t
          (let ((spec (interactive-form name)))
            (aset state slot old)
            (when spec
              (puthash entry (vector (list (cons name spec)) (list private))
                       nelisp--command-implementation-specs))
            (fset name entry)
            ;; The buffer operations of GNU byte code call their own copy.
            (when provider
              (setcdr provider entry)
              (fset (intern (concat "nelisp--bytecode-" (symbol-name name))) entry))))))
      (setq slot (1+ slot)))
    (setq nelisp--fl-state state)))

(when (fboundp 'nelisp--fl-current-column)
  (unless nelisp--command-implementation-specs
    (setq nelisp--command-implementation-specs (make-hash-table :test 'eq)))
  (emacs-cc-z-textentry-1--install))

(provide 'emacs-cc-z-textentry-1)

;;; emacs-cc-z-textentry-1.el ends here
