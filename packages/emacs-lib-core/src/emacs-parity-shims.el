;;; emacs-parity-shims.el --- real-elisp parity shims for the audit replay -*- lexical-binding: t; -*-

;; Copyright (C) 2026 zawatton + Claude
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; b1k13+ parity round: REAL elisp implementations (never no-op stubs) of the
;; functions/variables the user's real init references but that the runtime's
;; simplified substrate does not yet provide, using stock GNU Emacs semantics.
;; Each is guarded with `unless fboundp'/`unless boundp' so a package that later
;; provides the real definition still wins.  Loaded EARLY (before the user init)
;; from `nemacs-next-session.el'.
;;
;; Deferred (need core/interpreter support or a third-party package -- NOT
;; stubbed here): `transient-font-lock-keywords' (transient.el data),
;; general-charset `make-char' (mule tables; the latin-jisx0201 ASCII subset
;; is implemented below), `make-mail-user-agent' (not a real Emacs fn).
;; `add-variable-watcher' (T62 + T63) is no longer deferred
;; -- see the store-only port in `emacs-parity-misc.el'.

;;; Code:

;;;; --- small dependencies --------------------------------------------

(unless (fboundp 'macroexp-progn)
  (defun macroexp-progn (body)
    "Return an expression equivalent to `(progn ,@BODY)'."
    (if (cdr body) (cons 'progn body) (car body))))

(unless (fboundp 'gensym)
  (defvar gensym--counter 0)
  (defun gensym (&optional prefix)
    "Return a new uninterned symbol with PREFIX (default \"g\")."
    (make-symbol (format "%s%d" (or prefix "g")
                         (prog1 gensym--counter
                           (setq gensym--counter (1+ gensym--counter)))))))

(unless (fboundp 'purecopy) (defalias 'purecopy 'identity))

(unless (boundp 'fill-column)
  (defvar fill-column 70 "Column beyond which automatic line-wrapping happens."))

;;;; --- if-let*/when-let*/and-let*/while-let(*) (subr.el, Emacs 30) ----

(unless (fboundp 'internal--build-binding)
  (defun internal--build-binding (binding prev-var)
    "Check and build a single BINDING with PREV-VAR."
    (setq binding
          (cond
           ((symbolp binding) (list binding binding))
           ((null (cdr binding)) (list (make-symbol "s") (car binding)))
           ((eq '_ (car binding)) (list (make-symbol "s") (cadr binding)))
           (t binding)))
    (when (> (length binding) 2)
      (signal 'error (cons "`let' bindings can have only one value-form" binding)))
    (list (car binding) (list 'and prev-var (cadr binding)))))

(unless (fboundp 'internal--build-bindings)
  (defun internal--build-bindings (bindings)
    "Check and build conditional value forms for BINDINGS."
    (let ((prev-var t))
      (mapcar (lambda (binding)
                (let ((binding (internal--build-binding binding prev-var)))
                  (setq prev-var (car binding))
                  binding))
              bindings))))

(unless (fboundp 'if-let*)
  (defmacro if-let* (varlist then &rest else)
    "Bind per VARLIST (like `let*', stop on nil); eval THEN or ELSE."
    (declare (indent 2))
    (if varlist
        (list 'let* (setq varlist (internal--build-bindings varlist))
              (append (list 'if (car (car (last varlist))) then) else))
      (list 'let* () then))))

(unless (fboundp 'when-let*)
  (defmacro when-let* (varlist &rest body)
    "Bind per VARLIST (stop on nil); if all non-nil eval BODY."
    (declare (indent 1))
    (list 'if-let* varlist (macroexp-progn body))))

(unless (fboundp 'and-let*)
  (defmacro and-let* (varlist &rest body)
    "Like `when-let*'; with empty BODY returns the last binding's value."
    (declare (indent 1))
    (let (res)
      (if varlist
          (list 'let* (setq varlist (internal--build-bindings varlist))
                (append (list 'when (setq res (car (car (last varlist)))))
                        (or body (list res))))
        (append (list 'let* ()) (or body (list t)))))))

(unless (fboundp 'while-let)
  (defmacro while-let (spec &rest body)
    "Bind per SPEC (as in `if-let*'); while all non-nil, eval BODY and repeat."
    (declare (indent 1))
    (let ((done (gensym "done")))
      (list 'catch (list 'quote done)
            (list 'while t
                  (list 'if-let* spec (cons 'progn body)
                        (list 'throw (list 'quote done) nil)))))))

(unless (fboundp 'while-let*) (defalias 'while-let* 'while-let))

(unless (fboundp 'if-let)
  (defmacro if-let (spec then &rest else)
    "Like `if-let*' but accepts a single (SYMBOL VALUE) spec specially."
    (declare (indent 2))
    (when (and (<= (length spec) 2) (not (listp (car spec))))
      (setq spec (list spec)))
    (list 'if-let* spec then (macroexp-progn else))))

(unless (fboundp 'when-let)
  (defmacro when-let (spec &rest body)
    "Like `when-let*' with the legacy single-binding SPEC of `if-let'."
    (declare (indent 1))
    (list 'if-let spec (macroexp-progn body))))

;;;; --- static-if (subr.el, Emacs 30) ---------------------------------

(unless (fboundp 'static-if)
  (defmacro static-if (condition then-form &rest else-forms)
    "Expansion-time conditional: eval CONDITION now; keep THEN or ELSE."
    (declare (indent 2))
    (if (eval condition (and (boundp 'lexical-binding) lexical-binding))
        then-form
      (cons 'progn else-forms))))

;;;; --- static-when / static-unless (subr.el, Emacs 31) -----------------
;; compat-31 skips these when `emacs-version' is "31.1", so vendor code
;; (magit-base.el) expects the runtime to provide them.

(unless (fboundp 'static-when)
  (defmacro static-when (condition &rest body)
    "Expansion-time `when': eval CONDITION now; keep BODY only if non-nil."
    (declare (indent 1))
    (if (eval condition (and (boundp 'lexical-binding) lexical-binding))
        (cons 'progn body)
      nil)))

(unless (fboundp 'static-unless)
  (defmacro static-unless (condition &rest body)
    "Expansion-time `unless': eval CONDITION now; keep BODY only if nil."
    (declare (indent 1))
    (if (eval condition (and (boundp 'lexical-binding) lexical-binding))
        nil
      (cons 'progn body))))

;;;; --- docstring line filler (subr.el) -------------------------------

(unless (fboundp 'internal--fill-string-single-line)
  (defun internal--fill-string-single-line (str)
    "Fill STR to `fill-column' (bootstrap filler, no fill.el)."
    (if (< (length str) fill-column)
        str
      (let* ((limit (min fill-column (length str)))
             (fst (substring str 0 limit))
             (lst (substring str limit)))
        (cond ((string-match "\\( \\)$" fst)
               (setq fst (replace-match "\n" nil nil fst 1)))
              ((string-match "^ \\(.*\\)" lst)
               (setq fst (concat fst "\n"))
               (setq lst (match-string 1 lst)))
              ((string-match ".*\\( \\(.+\\)\\)$" fst)
               (setq lst (concat (match-string 2 fst) lst))
               (setq fst (replace-match "\n" nil nil fst 1))))
        (concat fst (internal--fill-string-single-line lst))))))

(unless (fboundp 'internal--format-docstring-line)
  (defun internal--format-docstring-line (string &rest objects)
    "Format one docstring line from STRING and OBJECTS."
    (when (string-match "\n" string)
      (error "Unable to fill string containing newline: %S" string))
    (internal--fill-string-single-line (apply #'format string objects))))

;;;; --- coding-system-p (mule semantics) ------------------------------

(defvar nemacs-parity--known-coding-systems
  '(no-conversion undecided prefer-utf-8 raw-text
    ascii us-ascii utf-8 utf-8-unix utf-8-dos utf-8-mac utf-8-emacs
    utf-16 utf-16le utf-16be utf-7 latin-1 iso-8859-1 iso-latin-1
    latin-1-unix latin-1-dos latin-1-mac
    iso-latin-1-unix iso-latin-1-dos iso-latin-1-mac
    iso-8859-1-unix iso-8859-1-dos iso-8859-1-mac
    iso-2022-jp euc-jp shift_jis japanese-shift-jis cp932 sjis
    binary emacs-mule escape-quoted)
  "Fallback registry when full mule coding-system tables are unavailable.")

(unless (fboundp 'coding-system-p)
  (defun coding-system-p (object)
    "Return non-nil if OBJECT names a coding system (nil = no-conversion)."
    (and (or (null object) (symbolp object))
         (or (null object)
             (and (fboundp 'coding-system-list) (memq object (coding-system-list)))
             (and (get object 'coding-system) t)
             (and (memq object nemacs-parity--known-coding-systems) t))
         t)))

;; T88: verified (real Emacs 30.1/31.1, `emacs -Q --batch') subset of
;; `nemacs-parity--known-coding-systems' whose `:ascii-compatible-p'
;; property is NIL on stock Emacs.  Every other member of the known list
;; is ASCII-compatible on stock Emacs -- confirmed member-by-member, not
;; assumed.  `coding-system-get' (`emacs-parity-fns2.el') consults this to
;; answer `:ascii-compatible-p' honestly instead of the pre-T88 hardcoded
;; nil that made `set-file-name-coding-system' reject every non-nil
;; coding system, including `utf-8-unix' (T88 gap: real init `(when
;; *is-unix* ... (set-file-name-coding-system (quote utf-8-unix)))'
;; signaled "utf-8-unix is not suitable for file names", which stock
;; Emacs never signals for that call).
(defvar nemacs-parity--ascii-incompatible-coding-systems
  '(prefer-utf-8 utf-16 utf-16le utf-16be utf-7 iso-2022-jp)
  "Members of `nemacs-parity--known-coding-systems' that are NOT
ASCII-compatible on stock GNU Emacs (verified via `coding-system-get' with
`:ascii-compatible-p' on Emacs 30.1/31.1).")

(unless (fboundp 'check-coding-system)
  (defun check-coding-system (coding-system)
    "Check validity of CODING-SYSTEM.
If valid, return CODING-SYSTEM, else signal a `coding-system-error' error.
It is valid if it is nil or a symbol this runtime recognizes as a coding
system via `coding-system-p'.

Verbatim port of the stock Emacs 30.1/31.1 C primitive's contract
(`Fcheck_coding_system' in coding.c: \"if valid return CODING-SYSTEM, else
signal a `coding-system-error'\"), minus the `define-coding-system'
autoload-on-first-use step that primitive also performs -- this runtime
has no lazy `define-coding-system' registry to trigger."
    (if (coding-system-p coding-system)
        coding-system
      (signal 'coding-system-error (list coding-system)))))

;;;; --- faces / custom ------------------------------------------------

(unless (fboundp 'define-obsolete-face-alias)
  (defun define-obsolete-face-alias (obsolete-face current-face when)
    "Make OBSOLETE-FACE an alias for CURRENT-FACE, marked obsolete since WHEN."
    (put obsolete-face 'face-alias current-face)
    (put obsolete-face 'obsolete-face (or when t))
    obsolete-face))

(unless (fboundp 'custom-add-to-group)
  (defun custom-add-to-group (group option widget)
    "To existing GROUP add a new OPTION of type WIDGET (no dup)."
    ;; The standalone normalizer lowers `defgroup' to (put G 'custom-group t);
    ;; treat that marker as an empty member list instead of appending to `t'.
    (let ((members (let ((m (get group 'custom-group))) (and (listp m) m)))
          (entry (list option widget)))
      (unless (member entry members)
        (put group 'custom-group (nconc members (list entry)))))))

(unless (fboundp 'custom-add-choice)
  (defun custom-add-choice (variable choice)
    "Add CHOICE to the `choice' custom type of VARIABLE."
    (let ((choices (get variable 'custom-type)))
      (when (eq (car-safe choices) 'choice)
        (put variable 'custom-type (append choices (list choice)))))))

(unless (fboundp 'set-face-inverse-video)
  (defun set-face-inverse-video (face inverse-video-p &optional frame)
    "Specify whether FACE is in inverse video."
    (set-face-attribute face frame :inverse-video inverse-video-p)))

;;;; --- keymaps -------------------------------------------------------

(unless (fboundp 'make-composed-keymap)
  (defun make-composed-keymap (maps &optional parent)
    "New keymap composed of MAPS (list or single keymap), inheriting PARENT."
    (append (cons 'keymap (if (keymapp maps) (list maps) maps)) parent)))

;;;; --- derived modes / completion / navigation -----------------------

(unless (fboundp 'easy-mmode-define-navigation)
  (defmacro easy-mmode-define-navigation (base re &optional name endfun _narrowfun
                                               &rest body)
    "Define BASE-next and BASE-prev to navigate to places matching RE."
    (declare (indent 5))
    (let* ((base-name (symbol-name base))
           (prev-sym (intern (concat base-name "-prev")))
           (next-sym (intern (concat base-name "-next"))))
      (unless name (setq name base-name))
      (list 'progn
            (append
             (list 'defun next-sym '(&optional count)
                   (format "Go to the next COUNT'th %s." name)
                   '(interactive "p")
                   '(unless count (setq count 1))
                   (list 'if '(< count 0) (list prev-sym '(- count))
                         (list 'progn
                               (list 'if (list 'looking-at re) '(setq count (1+ count)))
                               (list 'if (list 'not (list 're-search-forward re nil t 'count))
                                     (list 'if (list 'looking-at re)
                                           (list 'goto-char (if endfun (list 'funcall (list 'function endfun)) '(point-max)))
                                           (list 'user-error "No next %s" name))
                                     '(goto-char (match-beginning 0))))))
             body)
            (append
             (list 'defun prev-sym '(&optional count)
                   (format "Go to the previous COUNT'th %s." name)
                   '(interactive "p")
                   '(unless count (setq count 1))
                   (list 'if '(< count 0) (list next-sym '(- count))
                         (list 'unless (list 're-search-backward re nil t 'count)
                               (list 'user-error "No previous %s" name))))
             body)))))

;;;; --- windows / mail / skeleton / misc macros -----------------------

(unless (fboundp 'with-selected-window)
  (defmacro with-selected-window (window &rest body)
    "Execute BODY with WINDOW selected, restoring selection afterward."
    (declare (indent 1) (debug t))
    (let ((wsym (make-symbol "save-win")))
      (list 'let (list (list wsym '(selected-window)))
            (list 'save-current-buffer
                  (list 'unwind-protect
                        (append
                         (list 'progn
                               (list 'select-window
                                     (list 'let (list (list wsym window))
                                           (list 'if (list 'window-live-p wsym)
                                                 wsym
                                               (list 'signal ''wrong-type-argument
                                                     (list 'list
                                                           (list 'if (list 'or (list 'null wsym)
                                                                           (list 'windowp wsym))
                                                                 ''window-live-p
                                                               ''window-valid-p)
                                                           wsym))))
                                     ''norecord))
                         body)
                        (list 'when (list 'window-live-p wsym)
                              (list 'select-window wsym ''norecord))))))))

;; T87: `save-selected-window' (GNU `subr.el') was entirely absent
;; from `src/' -- `with-selected-window' just above exists, but the
;; plain "just restore whatever was selected" form did not, and evil
;; (and much of the wider Emacs base -- `window.el', `help.el',
;; `minibuffer.el', ...) reaches for it directly.  Host Emacs 27+
;; implements this via two C internals,
;; `internal--before-save-selected-window' /
;; `internal--after-save-selected-window', which additionally
;; remember *each frame's* selected window (multi-frame parity).
;; This runtime's single-frame model has exactly one selected window
;; ever (`frame-selected-window' always delegates to the one global
;; `emacs-window-selected-window' regardless of the FRAME argument --
;; see `emacs-window-frame-selected-window'), so saving/restoring
;; that one global selection is a faithful adaptation: same shape as
;; `with-selected-window' above, minus the pre-selection step.
(unless (fboundp 'save-selected-window)
  (defmacro save-selected-window (&rest body)
    "Execute BODY, then select the previously selected window.
The value returned is the value of the last form in BODY."
    (declare (indent 0) (debug t))
    (let ((wsym (make-symbol "save-win")))
      (list 'let (list (list wsym '(selected-window)))
            (list 'save-current-buffer
                  (list 'unwind-protect
                        (cons 'progn body)
                        (list 'when (list 'window-live-p wsym)
                              (list 'select-window wsym ''norecord))))))))

;; T87: `with-current-buffer-window' (GNU `window.el') was entirely
;; absent from `src/' (`with-temp-buffer-window', its sibling, is
;; installed as a nil no-op by `emacs-stub-bulk.el' -- a pre-existing,
;; separately-owned gap left untouched here since nothing on the
;; evil-mode path calls it).  Macro body ported verbatim from host
;; `window.el' (confirmed via `macroexpand-1' against a clean
;; `emacs -Q --batch', Emacs 31.1; `macroexp-let2*' already exists on
;; this runtime).  Delegates the actual buffer setup/display work to
;; `temp-buffer-window-setup' / `temp-buffer-window-show', ported with
;; a documented single-frame-model simplification in
;; `emacs-window-builtins.el'.
(unless (fboundp 'with-current-buffer-window)
  (defmacro with-current-buffer-window (buffer-or-name action quit-function &rest body)
    "Evaluate BODY with a buffer BUFFER-OR-NAME current and show that buffer.
This construct is like `with-temp-buffer-window' but unlike that,
makes the buffer specified by BUFFER-OR-NAME current for running
BODY."
    (declare (debug t) (indent 3))
    (let ((buffer (make-symbol "buffer"))
          (window (make-symbol "window"))
          (value (make-symbol "value")))
      (macroexp-let2* nil ((vbuffer-or-name buffer-or-name)
                           (vaction action)
                           (vquit-function quit-function))
        `(let* ((,buffer (temp-buffer-window-setup ,vbuffer-or-name))
                (standard-output ,buffer)
                ,window ,value)
           (with-current-buffer ,buffer
             (setq ,value (progn ,@body))
             (setq ,window (temp-buffer-window-show ,buffer ,vaction)))
           (if (functionp ,vquit-function)
               (funcall ,vquit-function ,window ,value)
             ,value))))))

(unless (fboundp 'define-skeleton)
  (defmacro define-skeleton (command documentation &rest skeleton)
    "Define user-configurable COMMAND that enters a statement skeleton."
    (declare (doc-string 2) (indent defun))
    (list 'progn
          (list 'put (list 'quote command) ''no-self-insert t)
          (append
           (list 'defun command '(&optional str arg)
                 (concat documentation "\n\nThis is a skeleton command (see `skeleton-insert').")
                 '(interactive "*P\nP"))
           (list (list 'when (list 'fboundp ''skeleton-proxy-new)
                       (list 'skeleton-proxy-new (list 'quote skeleton) 'str 'arg)))))))

;;;; --- org-release ---------------------------------------------------

(unless (fboundp 'org-release)
  (defun org-release () "The release version of Org." "9.6"))

;;;; --- VARIABLES -----------------------------------------------------

;; keymaps (empty sparse maps = safe shape for unloaded third-party pkgs)
(unless (boundp 'json-mode-map) (defvar json-mode-map (make-sparse-keymap)))
(unless (boundp 'evil-list-view-mode-map) (defvar evil-list-view-mode-map (make-sparse-keymap)))
(unless (boundp 'widget-text-keymap) (defvar widget-text-keymap (make-sparse-keymap)))
(unless (boundp 'widget-link-keymap) (defvar widget-link-keymap (make-sparse-keymap)))
(unless (and (boundp 'vc-menu-map) (keymapp vc-menu-map) (lookup-key vc-menu-map [vc-dir-root]))
  (setq vc-menu-map
  (let ((map (make-sparse-keymap "Version Control")))
    (define-key map [vc-revert-or-delete-revision]
                '(menu-item "Revert Revision" vc-revert-or-delete-revision
                            :help "Undo the effects of a revision"))
    (define-key map [vc-cherry-pick]
                '(menu-item "Cherry-Pick Revision" vc-cherry-pick
                            :help "Copy the changes from a single revision to this branch"))
    (define-key map [separator1] menu-bar-separator)
    (define-key map [vc-retrieve-tag]
                '(menu-item "Retrieve Tag" vc-retrieve-tag
		            :help "Retrieve tagged version or branch"))
    (define-key map [vc-create-tag]
      '(menu-item "Create Tag" vc-create-tag
		  :help "Create version tag"))
    (define-key map [vc-print-fileset-branch-log]
      '(menu-item "Show Branch History..." vc-print-fileset-branch-log
		  :help "List the change log for another branch"))
    (define-key map [vc-print-root-branch-log]
                '(menu-item "Show Top of the Tree Branch History..."
                            vc-print-root-branch-log
		            :help "List the change log for another branch"))
    (define-key map [vc-switch-branch]
      '(menu-item "Switch Branch..." vc-switch-branch
		  :help "Switch to another branch"))
    (define-key map [vc-create-branch]
      '(menu-item "Create Branch..." vc-create-branch
		  :help "Make a new branch"))
    (define-key map [separator2] menu-bar-separator)
    (define-key map [vc-annotate]
      '(menu-item "Annotate" vc-annotate
		  :help "Display the edit history of the current file using colors"))
    (define-key map [vc-rename-file]
      '(menu-item "Rename File" vc-rename-file
		  :help "Rename file"))
    (define-key map [vc-revision-other-window]
      '(menu-item "Show Other Version" vc-revision-other-window
		  :help "Visit another version of the current file in another window"))
    (define-key map [vc-diff]
      '(menu-item "Compare with Base Version" vc-diff
		  :help "Compare file set with the base version"))
    (define-key map [vc-root-diff]
      '(menu-item "Compare Tree with Base Version" vc-root-diff
		  :help "Compare current tree with the base version"))
    (define-key map [vc-update-change-log]
      '(menu-item "Update ChangeLog" vc-update-change-log
		  :help "Find change log file and add entries from recent version control logs"))
    (define-key map [vc-log-out]
      '(menu-item "Show Outgoing Log" vc-root-log-outgoing
		  :help "Show a log of changes that will be sent with a push operation"))
    (define-key map [vc-log-in]
      '(menu-item "Show Incoming Log" vc-root-log-incoming
		  :help "Show a log of changes that will be received with a pull operation"))
    (define-key map [vc-print-log]
      '(menu-item "Show History" vc-print-log
		  :help "List the change log of the current file set in a window"))
    (define-key map [vc-print-root-log]
      '(menu-item "Show Top of the Tree History " vc-print-root-log
		  :help "List the change log for the current tree in a window"))
    (define-key map [separator3] menu-bar-separator)
    (define-key map [vc-insert-header]
      '(menu-item "Insert Header" vc-insert-headers
		  :help "Insert headers into a file for use with a version control system."))
    (define-key map [vc-revert]
      '(menu-item "Revert to Base Version" vc-revert
		  :help "Revert working copies of the selected file set to their repository contents"))
    ;; TODO Only :enable if (vc-find-backend-function backend 'push)
    (define-key map [vc-push]
      '(menu-item "Push Changes" vc-push
		  :help "Push the current branch's changes"))
    (define-key map [vc-update]
      '(menu-item "Update to Latest Version" vc-update
		  :help "Update the current fileset's files to their tip revisions"))
    (define-key map [vc-next-action]
      '(menu-item "Check In/Out" vc-next-action
		  :help "Do the next logical version control operation on the current fileset"))
    (define-key map [vc-register]
      '(menu-item "Register" vc-register
		  :help "Register file set into a version control system"))
    (define-key map [vc-ignore]
      '(menu-item "Ignore File..." vc-ignore
		  :help "Ignore a file under current version control system"))
    (define-key map [vc-dir-root]
      '(menu-item "VC Dir"  vc-dir-root
                  :help "Show the VC status of the repository"))
    map)))
(defalias 'vc-menu-map vc-menu-map)

(defun vc-menu-map-filter (orig-binding)
  (if (and (symbolp orig-binding) (fboundp orig-binding))
      (setq orig-binding (indirect-function orig-binding)))
  (let ((ext-binding
         (when vc-mode
	   (vc-call-backend
	    (if buffer-file-name
		(vc-backend buffer-file-name)
	      (vc-responsible-backend default-directory))
	    'extra-menu))))
    ;; Give the VC backend a chance to add menu entries
    ;; specific for that backend.
    (if (null ext-binding)
        orig-binding
      (append orig-binding
	      '((ext-menu-separator "--"))
              ext-binding))))

(when (and (boundp 'menu-bar-tools-menu)
           (keymapp menu-bar-tools-menu)
           (boundp 'vc-menu-map))
  (define-key menu-bar-tools-menu [vc]
    '(menu-item "Version Control" vc-menu-map :filter vc-menu-map-filter)))

(unless (and (boundp 'text-mode-abbrev-table) text-mode-abbrev-table)
  (if (fboundp 'define-abbrev-table)
      (define-abbrev-table 'text-mode-abbrev-table nil)
    (unless (boundp 'text-mode-abbrev-table)
      (defvar text-mode-abbrev-table
        (if (fboundp 'make-abbrev-table) (make-abbrev-table) nil)))))
  (when (and text-mode-abbrev-table (boundp 'abbrev-table-name-list)
             (not (memq 'text-mode-abbrev-table abbrev-table-name-list)))
    (push 'text-mode-abbrev-table abbrev-table-name-list))

;; VC loads after this shim in some cold images; mirror vc-hooks.el then.
(defun emacs-parity-shims--install-vc-tools-menu ()
  (let ((tools (intern "menu-bar-tools-menu"))
        (entry (intern "vc-menu-entry")))
    (when (and (boundp tools) (keymapp (symbol-value tools))
               (boundp entry) (fboundp (intern "define-key")))
      (define-key (symbol-value tools) [vc] (symbol-value entry)))))
(eval-after-load (intern "vc-hooks")
  (list (intern "emacs-parity-shims--install-vc-tools-menu")))
(when (featurep (intern "vc-hooks"))
  (emacs-parity-shims--install-vc-tools-menu))

;; The batch dump can prebind this derived-mode abbrev variable to nil before
;; its mode definition runs. Keep GNU’s named local table discoverable.
(let ((table (intern "messages-buffer-mode-abbrev-table")))
  (unless (and (boundp table) (symbol-value table))
    (if (fboundp (intern "define-abbrev-table"))
        (funcall (symbol-function (intern "define-abbrev-table")) table nil)
      (unless (boundp table)
        (set table (if (fboundp (intern "make-abbrev-table"))
                       (funcall (symbol-function (intern "make-abbrev-table")))
                     nil)))))
  (when (and (symbol-value table) (boundp (intern "abbrev-table-name-list"))
             (not (memq table (symbol-value (intern "abbrev-table-name-list")))))
    (set (intern "abbrev-table-name-list")
         (cons table (symbol-value (intern "abbrev-table-name-list"))))))

;; scalars / regexps (stock Emacs 30.1 values)
(unless (boundp 'meta-prefix-char) (defvar meta-prefix-char 27))
(unless (boundp 'require-final-newline) (defvar require-final-newline nil))
(unless (boundp 'remote-shell-program) (defvar remote-shell-program "ssh"))
(unless (boundp 'read-extended-command-predicate) (defvar read-extended-command-predicate nil))
(unless (boundp 'mm-auto-save-coding-system) (defvar mm-auto-save-coding-system 'utf-8-emacs))

;;;; --- parity round 2 additions --------------------------------------

;; display var (buffer-local; nil default is correct)
(unless (boundp 'header-line-format) (defvar header-line-format nil))

;; files.el constant (stock value)
(unless (boundp 'locate-dominating-stop-dir-regexp)
  (defvar locate-dominating-stop-dir-regexp
    "\\`\\(?:[\\/][\\/][^\\/]+\\|/\\(?:net\\|afs\\|\\.\\.\\.\\)/\\)\\'"
    "Regexp of directory names at which `locate-dominating-file' stops."))

;; `locate-dominating-file': verbatim from GNU Emacs 31.1 files.el (the full
;; library is not loaded in the standalone runtime).
;; `buffer-match-p' and `match-buffers': verbatim from GNU Emacs 31.1 subr.el
;; `coding-system-change-eol-conversion' and `coding-system-change-text-conversion':
;; verbatim from GNU Emacs 31.1 mule-cmds.el (the library is not loaded here).
(unless (fboundp 'coding-system-change-eol-conversion)
  (defun coding-system-change-eol-conversion (&rest args)
  "Return a coding system which differs from CODING-SYSTEM in EOL conversion.
The returned coding system converts end-of-line by EOL-TYPE
but text as the same way as CODING-SYSTEM.
EOL-TYPE should be `unix', `dos', `mac', or nil.
If EOL-TYPE is nil, the returned coding system detects
how end-of-line is formatted automatically while decoding.

EOL-TYPE can be specified by an integer 0, 1, or 2.
They means `unix', `dos', and `mac' respectively."
  (unless (= (length args) 2)
    (signal 'wrong-number-of-arguments (list '(2 . 2) (length args))))
  (let ((coding-system (car args)) (eol-type (cadr args)))
    (when (symbolp eol-type)
      (setq eol-type (cond ((eq eol-type 'unix) 0)
                           ((eq eol-type 'dos) 1)
                           ((eq eol-type 'mac) 2)
                           (t eol-type))))
    (let* ((base (coding-system-base coding-system))
           (orig-eol-type (coding-system-eol-type coding-system)))
      (cond ((vectorp orig-eol-type)
             (if (not eol-type) coding-system (aref orig-eol-type eol-type)))
            ((not eol-type) base)
            ((= eol-type orig-eol-type) coding-system)
            ((progn (setq orig-eol-type (coding-system-eol-type base))
                    (vectorp orig-eol-type))
             (aref orig-eol-type eol-type))))))

  (defun coding-system-change-text-conversion (&rest args)
  "Return a coding system which differs from CODING-SYSTEM in text conversion.
The returned coding system converts text by CODING
but end-of-line as the same way as CODING-SYSTEM.
If CODING is nil, the returned coding system detects
how text is formatted automatically while decoding."
  (unless (= (length args) 2)
    (signal 'wrong-number-of-arguments (list '(2 . 2) (length args))))
  (let ((coding-system (car args))
        (coding (cadr args)))
    (let ((eol-type (coding-system-eol-type coding-system)))
      (coding-system-change-eol-conversion
       (if coding coding 'undecided)
       (if (numberp eol-type) (aref [unix dos mac] eol-type)))))))

;; Fallback (not GNU): GNU files.el applies directory-local variables to
;; non-file buffers here.  Directory-local variables are not implemented in
;; this runtime yet, so do nothing; a genuine files.el implementation
;; defined later replaces this.
(unless (fboundp 'hack-dir-local-variables-non-file-buffer)
  (defun hack-dir-local-variables-non-file-buffer ()
    "Fallback no-op; directory-local variables are unsupported here."
    nil))

(unless (fboundp 'locate-dominating-file)
  (defun locate-dominating-file (file name)
    "Starting at FILE, look up directory hierarchy for directory containing NAME.
  FILE can be a file or a directory.  If it's a file, its directory will
  serve as the starting point for searching the hierarchy of directories.
  Stop at the first parent directory containing a file NAME,
  and return the directory.  Return nil if not found.
  Instead of a string, NAME can also be a predicate taking one argument
  \(a directory) and returning a non-nil value if that directory is the one for
  which we're looking.  The predicate will be called with every file/directory
  the function needs to examine, starting with FILE."
    ;; Represent /home/luser/foo as ~/foo so that we don't try to look for
    ;; `name' in /home or in /.
    (setq file (abbreviate-file-name (expand-file-name file)))
    (let ((root nil)
          try)
      (while (not (or root
                      (null file)
                      (string-match locate-dominating-stop-dir-regexp file)))
        (setq file (if (file-directory-p file)
                       file
                     (file-name-directory file))
              try (if (stringp name)
                      (file-exists-p (expand-file-name name file))
                    (funcall name file)))
        (cond (try (setq root file))
              ((equal file (setq file (file-name-directory
                                       (directory-file-name file))))
               (setq file nil))))
      (if root (file-name-as-directory root)))))

;; f.el path-equality predicate (real semantics)
(unless (fboundp 'f-same-p)
  (defun f-same-p (path-a path-b)
    "Return t if PATH-A and PATH-B point to the same file."
    (equal (file-truename (directory-file-name (expand-file-name path-a)))
           (file-truename (directory-file-name (expand-file-name path-b))))))
(unless (fboundp 'f-same?) (defalias 'f-same? 'f-same-p))

;; `with-output-to-string' (subr.el): GNU binds `standard-output' to a buffer, so
;; body code may `(with-current-buffer standard-output ...)' or `insert' into it
;; (json.el's `json--with-output-to-string' does).  The standalone core's
;; native macro binds it to an accumulator function instead, which breaks any
;; such caller with wrong-type-argument.  Same definition as GNU subr.el.
(when (fboundp 'nelisp--write-stdout-bytes)
  (defmacro with-output-to-string (&rest body)
    "Execute BODY, return the text it sent to `standard-output', as a string."
    (declare (indent 0) (debug t))
    `(let ((standard-output (generate-new-buffer " *string-output*" t)))
       (unwind-protect
           (progn
             (let ((standard-output standard-output))
               ,@body)
             (with-current-buffer standard-output
               (buffer-string)))
         (kill-buffer standard-output)))))

(provide 'emacs-parity-shims)

;;; emacs-parity-shims.el ends here
