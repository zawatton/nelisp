;;; standalone-source-normalize.el --- host-side standalone source rewrites  -*- lexical-binding: t; -*-

;;; Commentary:

;; Small source-to-source rewrites for feeding Emacs Lisp into the standalone
;; NeLisp reader from nelisp-emacs tooling.  These are intentionally kept here,
;; not in nelisp: they adapt Emacs compatibility forms to the current standalone
;; evaluator without changing the pure Elisp runtime boundary.

;;; Code:

(defvar standalone-source-normalize-cache-directory nil
  "Directory for cached normalized top-level source forms.
When nil, source normalization always reads the source file directly.")

(defconst standalone-source-normalize-cache-version 146
  "Cache format version for normalized standalone source forms.
Bump this whenever normalization semantics change so stale cache entries
self-invalidate; the cache key otherwise only covers the source file's
truename/mtime/size, not the normalizer's own behavior (Doc 33 item 234:
version 130 retains core regex builder bodies even when they exceed the
generic large-defun replay threshold; 133 is the merge of that line with
the branch that added a content digest to the cached file state, so
entries written by either side are discarded rather than trusted; 145 is
the origin/main merge of that line 133 with the feature branch's own
independent bumps up to 144, so entries written under either pre-merge
lineage are discarded rather than trusted; 146 retains the generated files
provider's `insert-directory' body).")

(defvar standalone-source-normalize-enable-bundled-ignore-defuns t
  "When non-nil, rewrite selected bundled defun groups to `ignore'.

Diagnostic bundle generation can use this to keep long vendor replays under
control.  Workflow-oriented bridge bundles can bind it to nil so those
functions keep their real vendor bodies.")

(defvar standalone-source-normalize-force-retain-defun-symbols
  '(dired-mode dired-insert-directory)
  "Top-level function symbols that must keep their real bodies.

This overrides both generic large-defun elision and the narrower per-symbol
elision lists for bundle builds that need actual workflow behavior.
The default keeps the two GNU `dired.el' entry points that the genuine
Dired workflow needs (`dired-mode', `dired-insert-directory').")

(defvar standalone-source-normalize-read-max-lisp-eval-depth 10000
  "Maximum Lisp nesting depth while reading vendor source for normalization.")

(defvar standalone-source-normalize-large-defun-character-limit 3500
  "Maximum printed top-level defun size retained during standalone replay.
Larger function bodies are elided to keep large vendor loads within the
standalone reader's current cumulative allocation envelope.")

(defvar standalone-source-normalize-elided-defun-symbols
  '(org-auto-repeat-maybe
    org-scan-tags
    org-make-tags-matcher
    org-map-entries
    org-agenda-get-sexps
    org-class
    org-agenda-add-entry-to-org-agenda-diary-file
    org-agenda-insert-diary-as-top-level
    org-agenda-insert-diary-make-new-entry
    org-agenda-diary-entry
    org-agenda-execute-calendar-command
    org-agenda-phases-of-moon
    org-agenda-holidays
    org-agenda-sunrise-sunset
    org-agenda-goto-calendar
    org-calendar-goto-agenda
    org-agenda-convert-date
    org-agenda-bulk-marked-p
    org-agenda-bulk-mark
    org-agenda-bulk-mark-all
    org-agenda-bulk-mark-regexp
    org-agenda-bulk-unmark
    org-agenda-bulk-toggle-all
    org-agenda-bulk-toggle
    org-agenda-bulk-remove-overlays
    org-agenda-bulk-unmark-all
    org-agenda-show-clocking-issues
    org-agenda-check-clock-gap
    org-element--properties-mapc
    org-element--deferred-resolve-force-rec
    org-element--deferred-resolve-rec
    org-element-properties-resolve
    ;; Help introspection is outside the current load/provide proof surface.
    ;; Keep the callable symbol while avoiding another accumulated REPL crash.
    help-fns--analyze-function
    ;; Link-selection UI walks Org buffers and can spin in the accumulated
    ;; replay envelope; callability is enough for the current proof.
    org-offer-links-in-entry
    org-do-occur
    org-mark-ring-push
    org-mark-ring-goto
    org-follow-timestamp-link
    org-get-org-file)
  "Top-level defuns whose bodies are elided during standalone replay.
These functions sit in large UI/vendor subsystems where callability matters
for replay coverage, but installing the full function body currently exceeds
the standalone reader's cumulative load envelope.")

(defvar standalone-source-normalize-unmarked-elided-defun-symbols
  '(org--create-inline-image
    org-element--properties-mapc
    org-element--deferred-resolve-force-rec
    org-element--deferred-resolve-rec
    org-footnote-in-valid-context-p
    org-footnote-at-reference-p
    org-footnote-at-definition-p
    org-footnote--allow-reference-p
    org-footnote--clear-footnote-section
    org-footnote--set-label
    org-footnote--collect-references
    org-footnote--collect-definitions
    org-footnote--goto-local-insertion-point
    org-footnote-get-next-reference
    org-footnote-next-reference-or-definition
    org-footnote-goto-definition
    org-footnote-goto-previous-reference
    org-footnote-normalize-label
    org-footnote-get-definition
    org-footnote-all-labels
    org-footnote-unique-label
    org-footnote-new
    org-footnote-create-definition
    org-footnote-delete-references
    org-footnote-delete-definitions
    org-footnote-delete
    org-footnote-renumber-fn:N
    org-footnote-sort
    org-footnote-normalize
    org-footnote-auto-adjust-maybe
    org-footnote-action)
  "Top-level defuns elided to an `ignore' function cell without markers.
This is narrower than `standalone-source-normalize-elided-defun-symbols' for
callability-only UI functions that appear after enough cumulative property
traffic for even a stub function definition to exceed the standalone replay
envelope.")

(defvar standalone-source-normalize-retained-large-defun-symbols
  '(nelisp-rx--build
    ;; GNU startup owns the init path and its command-line control flow.
    normal-top-level
    command-line
    command-line-1
    ;; Replay initializes propertized defaults, and startup messages edit
    ;; *Messages* through the ordinary buffer insertion path.
    emacs-buffer-string-text-property
    emacs-buffer-builtins--change-edit
    ;; Every VC backend command (`vc-diff', `vc-print-log', ...) runs through
    ;; `vc-do-command'; an elided body makes the VC workflow unusable.
    vc-do-command
    ;; GNU comint's input path (RET in shell, ielm and every comint mode);
    ;; the NeLisp comint shim used to stand in for it.
    comint-send-input
    ;; GNU shell.el's `shell' command (4211 printed characters).
    shell
    ;; GNU replace.el: query-replace-regexp's interactive spec, the occur
    ;; collector and the engine behind every (query-)replace command.
    query-replace-regexp
    occur-engine
    perform-replace
    ;; GNU info.el: the dir-file merger behind (info) and the node
    ;; fontifier run by every Info node display.
    Info-insert-dir
    Info-fontify-node
    ;; GNU dired-aux.el: the engine behind dired's copy/rename/symlink
    ;; commands, its caller, and the `!' shell command.
    dired-create-files
    dired-do-create-files
    dired-do-shell-command
    ;; GNU vc.el / vc-git.el / vc-dir.el / vc-annotate.el command bodies.
    vc-next-action
    vc-checkin
    vc--pick-or-revert
    vc--apply-to-other-working-tree
    vc-git-after-dir-status-stage
    vc-git--checkin
    vc-dir-update
    vc-annotate
    ;; GNU mule.el (emacs-mule-gnu.el): the coding detector behind
    ;; `set-auto-coding'.
    find-auto-coding
    ;; The baked regex bridge calls this on every string/buffer match.
    ;; Eliding it to a nil stub silently kills the whole regex surface.
    nelisp-rx--match-from
    ;; Task #17 M2: load-bearing functions in the Magit bridge bundle
    ;; whose generic size-based elision silently corrupts the status
    ;; buffer path rather than merely trimming optional UI:
    ;; - `format-spec' returning nil makes every Magit buffer name nil
    ;;   (magit-generate-buffer-name-default-function), aborting
    ;;   `magit-generate-new-buffer' with wrong-type-argument.
    ;; - `eieio-defclass-internal' returning nil makes every `defclass'
    ;;   in the chain (magit-section's whole section class hierarchy)
    ;;   a silent no-op.
    ;; - `magit-diff-wash-diff' returning nil silently empties the
    ;;   unstaged/staged diff sections a status buffer is asserted on.
    format-spec
    eieio-defclass-internal
    magit-diff-wash-diff
    ;; sh-script.el builds its SMIE grammars at LOAD time:
    ;; (defconst sh-smie-sh-grammar (smie-prec2->grammar
    ;;    (smie-bnf->prec2 ...))), and `smie-bnf->prec2' calls
    ;; `smie-bnf--closer-alist'.  Eliding any of the three turns the
    ;; whole sh-script (and downstream org-babel shell) load into a
    ;; cascade of void-variable failures.  Runtime-only large smie
    ;; defuns (`smie-next-sexp', `smie-indent-keyword') stay elided.
    smie-bnf->prec2
    smie-bnf--closer-alist
    smie-prec2->grammar
    ;; GNU cl-macs.el's arglist destructurer: every `cl-defun'/`cl-defmacro'/
    ;; `cl-destructuring-bind' expansion with &key/&optional-default (e.g.
    ;; the vendor Magit chain's part3 top-level forms) calls it at expansion
    ;; time.  The elided placeholder signalled "Standalone source body
    ;; elided: cl--do-arglist" and aborted the bundle load.
    cl--do-arglist
    ;; The `cl-loop' clause parser (the only other large cl-macs.el defun).
    cl--parse-loop-clause)
  "Top-level defuns exempt from generic large-body replay elision.
These symbols are core runtime substrate where replacing the body with a
callable nil stub silently corrupts downstream semantics.")

(defvar standalone-source-normalize-elided-defconst-symbols
  '(emoji--labels emoji--derived emoji--names)
  "Top-level defconsts whose large UI data is elided during replay.
The binding is preserved, but table/list contents are dropped when they are
not needed for runtime callability coverage.")

(defvar standalone-source-normalize-dropped-defconst-symbols
  '(org-list-end-re
    org-list-full-item-re
    org-entities
    org-footnote-re
    org-footnote-definition-re
    org-footnote-forbidden-blocks
    emacs-major-version
    emacs-minor-version
    emacs-build-system
    emacs-build-time
    emacs-build-number)
  "Top-level defconst symbols dropped because bootstrap provides defaults.")

(defvar standalone-source-normalize-dropped-defvar-symbols
  '(org-checkbox-statistics-hook
    org-list-forbidden-blocks
    org--item-re-cache
    org-last-indent-begin-marker
    org-last-indent-end-marker
    org-macro-templates
    org-macro--counter-table
    org-babel-error-buffer-name
    motif-version-string
    gtk-version-string
    ns-version-string
    cairo-version-string
    emacs-repository-version
    emacs-repository-branch)
  "Top-level defvar symbols dropped because bootstrap provides defaults.")

(defvar standalone-source-normalize-dropped-defcustom-symbols
  '(org-footnote-section
    org-footnote-define-inline
    org-footnote-auto-label
    org-footnote-auto-adjust
    org-footnote-fill-after-inline-note-extraction
    org-cycle-include-plain-lists
    org-list-demote-modify-bullet
    org-plain-list-ordered-item-terminator
    org-list-allow-alphabetical
    org-list-two-spaces-after-bullet-regexp
    org-list-automatic-rules
    org-list-use-circular-motion
    org-checkbox-hierarchical-statistics
    org-list-indent-offset
    org-entities-user
    org-faces-easy-properties
    org-todo-keyword-faces
    org-priority-faces
    org-tag-faces
    org-fontify-quote-and-verse-blocks
    org-agenda-deadline-faces
    org-n-level-faces
    org-cycle-level-faces
    org-cite-natbib-options
    org-cite-natbib-bibliography-style
    org-cite-biblatex-options
    org-cite-biblatex-styles
    org-cite-biblatex-style-shortcuts
    three-step-help
    help-for-help-use-variable-pitch)
  "Top-level defcustom symbols dropped because bootstrap provides defaults.
These options appear late enough in large vendor loads that even a plain
binding form can exceed the current standalone replay envelope.")

(defvar standalone-source-normalize-lightweight-defcustom-symbols
  '(org-link-doi-server-url
    text-mode-hook
    text-mode-ispell-word-completion)
  "Top-level defcustom symbols rewritten to plain bindings during replay.")

(defvar standalone-source-normalize-forward-defalias-symbols
  '((org-save-outline-visibility . org-fold-save-outline-visibility)
    (ad-activate-internal . ad-activate))
  "Alias pairs rewritten to late-bound trampolines during standalone replay.

The standalone `defalias' path can still force target resolution for some
forward aliases.  Use a trampoline only for known vendor aliases that are
installed before their target file is replayed.")

(defvar standalone-source-normalize-dropped-defface-symbols
  '(org-checkbox-statistics-todo
    org-checkbox-statistics-done
    org-table
    org-table-row
    org-table-header
    org-formula
    org-code
    org-meta-line
    org-document-title
    org-document-info
    org-document-info-keyword
    org-block
    org-block-begin-line
    org-block-end-line
    org-inline-src-block
    org-verbatim
    org-quote
    org-verse
    org-clock-overlay
    org-agenda-structure
    org-agenda-structure-secondary
    org-agenda-structure-filter
    org-agenda-date
    org-agenda-date-today
    org-agenda-date-weekend-today
    org-agenda-clocking
    org-agenda-date-weekend
    org-scheduled
    org-scheduled-today
    org-agenda-dimmed-todo-face
    org-scheduled-previously
    org-imminent-deadline
    org-upcoming-deadline
    org-upcoming-distant-deadline
    org-agenda-restriction-lock
    org-agenda-filter-tags
    org-agenda-filter-category
    org-agenda-filter-effort
    org-agenda-filter-regexp
    org-time-grid
    org-agenda-current-time
    org-agenda-diary
    org-agenda-calendar-daterange
    org-agenda-calendar-event
    org-agenda-calendar-sexp
    org-latex-and-related
    org-macro
    org-tag-group
    org-mode-line-clock
    org-mode-line-clock-overrun)
  "Top-level defface symbols dropped when late Org face replay is too large.")

(defvar standalone-source-normalize-dropped-defmacro-symbols
  '(make-help-screen)
  "Top-level `defmacro' symbols dropped because bootstrap provides shims.")

(defvar standalone-source-normalize-dropped-define-minor-mode-symbols
  '(org-list-checkbox-radio-mode)
  "Top-level `define-minor-mode' symbols dropped because bootstrap provides shims.")

(defvar standalone-source-normalize-bundled-ignore-defun-groups
  '((org-capture-place-template
     org-capture-place-entry
     org-capture-place-item
     org-capture-place-table-line
     org-capture-place-plain-text)
    (org-capture-goto-target
     org-capture-get-indirect-buffer
     org-capture-verify-tree
     org-capture-select-template)
    (org-capture-fill-template
     org-capture-escaped-%
     org-capture-expand-embedded-elisp
     org-capture--expand-keyword-in-embedded-elisp)
    (org-capture-inside-embedded-elisp-p
     org-capture-import-remember-templates)
    (org-anniversary
     org-cyclic
     org-block
     org-date
     org-class)
    (org-agenda-get-progress
     org-get-closed
     org-agenda-show-clocking-issues
     org-agenda-check-clock-gap
     org-agenda-get-blocks
     org-agenda-deadline-face
     org-agenda-get-deadlines
     org-agenda-get-scheduled)
    (org-agenda-add-entry-to-org-agenda-diary-file
     org-agenda-insert-diary-as-top-level
     org-agenda-insert-diary-make-new-entry
     org-agenda-diary-entry
     org-agenda-execute-calendar-command
     org-agenda-phases-of-moon
     org-agenda-holidays
     org-agenda-sunrise-sunset
     org-agenda-goto-calendar
     org-calendar-goto-agenda
     org-agenda-convert-date)
    (org-agenda-bulk-marked-p
     org-agenda-bulk-mark
     org-agenda-bulk-mark-all
     org-agenda-bulk-mark-regexp
     org-agenda-bulk-unmark
     org-agenda-bulk-toggle-all
     org-agenda-bulk-toggle
     org-agenda-bulk-remove-overlays
     org-agenda-bulk-unmark-all
     org-agenda-bulk-action
     org-agenda-capture
     org-agenda-reapply-filters
     org-agenda-drag-line-forward
     org-agenda-drag-line-backward
     org-agenda-show-the-flagging-note
     org-agenda-remove-flag
     org-agenda-get-any-marker
     org-agenda-to-appt
     org-agenda-today-p
     org-agenda-todo-yesterday
     org-agenda-ctrl-c-ctrl-c)
    (org-element--deferred-resolve-force-rec
     org-element--deferred-resolve-rec)
    (org-footnote-in-valid-context-p
     org-footnote-at-reference-p
     org-footnote-at-definition-p
     org-footnote--allow-reference-p
     org-footnote--clear-footnote-section
     org-footnote--set-label
     org-footnote--collect-references
     org-footnote--collect-definitions
     org-footnote--goto-local-insertion-point
     org-footnote-get-next-reference
     org-footnote-next-reference-or-definition
     org-footnote-goto-definition
     org-footnote-goto-previous-reference
     org-footnote-normalize-label
     org-footnote-get-definition
     org-footnote-all-labels
     org-footnote-unique-label
     org-footnote-new
     org-footnote-create-definition
     org-footnote-delete-references
     org-footnote-delete-definitions
     org-footnote-delete
     org-footnote-renumber-fn:N
     org-footnote-sort
     org-footnote-normalize
     org-footnote-auto-adjust-maybe
     org-footnote-action)
    (org-list-at-regexp-after-bullet-p
     org-list-in-valid-context-p
     org-in-item-p
     org-at-item-p
     org-at-item-bullet-p
     org-at-item-timer-p
     org-at-item-description-p
     org-at-item-checkbox-p
     org-at-item-counter-p
     org-list-context
     org-list-struct
     org-list-struct-assoc-end
     org-list-prevs-alist
     org-list-parents-alist
     org-list--delete-metadata
     org-list-get-nth
     org-list-set-nth
     org-list-get-ind
     org-list-set-ind
     org-list-get-bullet
     org-list-set-bullet
     org-list-get-counter
     org-list-get-checkbox
     org-list-set-checkbox
     org-list-get-tag
     org-list-get-item-end
     org-list-get-item-end-before-blank
     org-list-get-parent
     org-list-has-child-p
     org-list-get-next-item
     org-list-get-prev-item
     org-list-get-subtree
     org-list-get-all-items
     org-list-get-children
     org-list-get-top-point
     org-list-get-bottom-point
     org-list-get-list-begin
     org-list-get-last-item
     org-list-get-list-end
     org-list-get-list-type
     org-list-get-item-number
     org-list-search-generic
     org-list-search-backward
     org-list-search-forward
     org-list-bullet-string
     org-list-swap-items
     org-list-separating-blank-lines-number
     org-list-insert-item
     org-list-delete-item
     org-list-send-item
     org-list-struct-outdent
     org-list-struct-indent
     org-list-use-alpha-bul-p
     org-list-inc-bullet-maybe
     org-list-struct-fix-bul
     org-list-struct-fix-ind
     org-list-struct-fix-box
     org-list-struct-fix-item-end
     org-list-struct-apply-struct
     org-list-write-struct
     org-apply-on-list
     org-list-set-item-visibility
     org-list-item-body-column
     org-beginning-of-item
     org-beginning-of-item-list
     org-end-of-item-list
     org-end-of-item
     org-previous-item
     org-next-item
     org-move-item-down
     org-move-item-up
     org-insert-item
     org-list-repair
     org-cycle-list-bullet
     org-toggle-radio-button
     org-at-radio-list-p
     org-toggle-checkbox
     org-reset-checkbox-state-subtree
     org-update-checkbox-count
     org-get-checkbox-statistics-face
     org-update-checkbox-count-maybe
     org-list-indent-item-generic
     org-outdent-item
     org-indent-item
     org-outdent-item-tree
     org-indent-item-tree
     org-cycle-item-indentation
     org-sort-list
     org-toggle-item
     org-list-to-lisp
     org-list-make-subtree
     org-list-to-generic
     org-list--depth
     org-list--trailing-newlines
     org-list--generic-eval
     org-list--to-generic-plain-list
     org-list--to-generic-item
     org-list-to-latex
     org-list-to-html
     org-list-to-texinfo
     org-list-to-org
     org-list-to-subtree))
  "Defun groups emitted as one `ignore' callable bundle during replay.
The first symbol in each group emits all aliases; later symbols are dropped.")

(defvar standalone-source-normalize-current-file nil
  "Basename of the file currently being normalized, or nil.")

(defvar standalone-source-normalize-dropped-source-files
  '("org-inlinetask.el" "ol-doi.el" "ol-mhe.el" "ol-w3m.el" "ol-irc.el"
    "tempo.el" "org-tempo.el" "inline.el" "easymenu.el" "let-alist.el"
    "radix-tree.el" "text-property-search.el" "thunk.el" "env.el"
    "fileloop.el" "rmc.el" "generate-lisp-file.el" "obarray.el"
    "soundex.el" "cursor-sensor.el" "indent-aux.el"
    "display-fill-column-indicator.el" "thingatpt.el" "time-date.el"
	    "iso8601.el" "parse-time.el" "uni-lowercase.el" "uni-mirrored.el"
	    "uni-special-lowercase.el" "uni-special-titlecase.el"
	    "uni-special-uppercase.el" "uni-titlecase.el" "uni-uppercase.el"
	    "tabify.el" "rot13.el" "underline.el" "widget.el" "dos-vars.el"
	    "mb-depth.el" "ietf-drums.el" "rfc2045.el" "hmac-def.el"
	    "hmac-md5.el" "rfc2104.el" "md4.el" "compat.el"
	    "shorthands.el" "dynamic-setting.el" "uni-decimal.el"
	    "uni-digit.el" "uni-numeric.el" "benchmark.el"
	    "password-cache.el" "double.el" "chistory.el" "scroll-lock.el"
	    "thread.el" "qp.el" "mailheader.el" "yenc.el" "flow-fill.el"
	    "uudecode.el" "tq.el" "mail-prsvr.el" "mm-util.el"
	    "rfc2047.el" "rfc2231.el" "mail-parse.el" "rfc6068.el"
	    "mail-utils.el" "rfc822.el" "ietf-drums-date.el" "binhex.el"
	    "sasl.el" "sasl-cram.el" "sasl-digest.el" "sasl-scram-rfc.el"
	    "sasl-scram-sha256.el" "ntlm.el" "sasl-ntlm.el" "compface.el"
	    "tramp-uu.el" "trampver.el" "bobcat.el" "cygwin.el" "vt200.el"
	    "linux.el" "vt100.el" "AT386.el" "news.el" "lk201.el"
	    "w32console.el" "meese.el" "ps-def.el" "ps-print-loaddefs.el"
	    "glyphless-mode.el" "word-wrap-mode.el" "sqlite.el"
	    "url-future.el" "url-domsuf.el" "vt100-led.el" "khmer.el"
	    "cham.el" "czech.el" "slovak.el" "georgian.el" "sinhala.el"
	    "romanian.el" "utf-8-lang.el" "burmese.el" "tai-viet.el"
	    "english.el" "lao.el" "greek.el" "ethiopic.el" "philippine.el"
	    "korean.el" "vietnamese.el" "thai.el" "tv-util.el"
	    "cyril-util.el" "indonesian.el" "korea-util.el" "china-util.el"
	    "cyrillic.el" "hebrew.el" "japanese.el" "viet-util.el"
	    "chinese.el" "japan-util.el" "misc-lang.el" "studly.el"
	    "dissociate.el" "makesum.el" "vt-control.el" "flow-ctrl.el"
	    "talk.el" "nxml-maint.el" "nxml-util.el" "vc-filewise.el"
	    "pgg-def.el" "autoconf.el" "gssapi.el" "scroll-all.el"
	    "utf-7.el" "rfc2368.el" "master.el"
	    "helper.el" "holiday-loaddefs.el" "loaddefs.el"
	    "theme-loaddefs.el" "esh-module-loaddefs.el"
	    "diary-loaddefs.el" "texinfo-loaddefs.el" "calc-loaddefs.el"
	    "rfc1843.el" "nxml-enc.el" "bibtex-style.el"
	    "dictionary-connection.el" "m4-mode.el" "cookie1.el"
	    "spook.el" "yow.el" "bruce.el" "autoarg.el" "tvi970.el"
	    "sun.el" "subdirs.el" "edt-lk201.el" "edt-vt100.el"
	    "rng-util.el" "rng-dt.el" "url-privacy.el"
	    "edt-pc.el" "w32-vars.el" "novice.el" "page.el"
	    "cl-compat.el" "elide-head.el" "iimage.el"
	    "emacs-authors-mode.el" "textsec-check.el" "debug-early.el"
	    "calc-macs.el" "kinsoku.el" "latexenc.el" "reposition.el"
	    "ansi-osc.el" "morse.el" "mh-buffers.el" "make.el"
	    "cedet-files.el" "epa-hook.el" "makefile-edit.el"
	    "isearch-x.el" "wyse50.el" "gulp.el" "ediff-hook.el"
	    "ld-script.el" "dig.el" "rng-pttrn.el" "sieve-mode.el"
	    "bat-mode.el" "netrc.el" "minibuf-eldef.el" "visual-wrap.el"
	    "display-line-numbers.el" "mouse-copy.el" "animate.el"
	    "gmm-utils.el" "userlock.el" "rfn-eshadow.el" "asm-mode.el"
	    "bib-mode.el" "reveal.el" "emacs-lock.el" "linum.el"
	    "refill.el" "nnnil.el" "po.el" "cedet.el" "cc-compat.el"
	    "cedet-cscope.el" "metamail.el" "string-edit.el"
	    "flymake-cc.el" "external-completion.el" "yank-media.el"
	    "cyril-jis.el" "cedet-idutils.el" "sup-mouse.el"
	    "cedet-global.el" "mantemp.el" "ediff-vers.el" "gs.el"
	    "unrmail.el" "backquote.el" "dirtrack.el" "keypad.el"
	    "rtree.el" "executable.el" "shadow.el" "cl-font-lock.el"
	    "starttls.el" "diff.el" "dos-fns.el" "crm.el"
	    "epg-config.el" "subword.el" "font-core.el")
  "Files whose top-level forms are omitted entirely during replay.
These late vendor add-ons are outside the current standalone proof surface and
are more stable as load-only no-ops until their runtime surface is needed.")

(defvar standalone-source-normalize-elided-require-features-by-file
  '((("org-element-ast.el") org-macs inline subr-x)
    (("org-list.el") org-macs cl-lib org-compat org-fold-core org-footnote)
    (("org-entities.el") org-macs seq)
    (("org-macro.el") org-macs cl-lib org-compat)
    (("ob-eval.el") org-macs)
    (("org-faces.el") org-macs)
    (("oc-bibtex.el") org-macs oc)
    (("oc-natbib.el") org-macs oc)
    (("oc-biblatex.el") org-macs map oc)
    (("ol-doi.el") org-macs ol)
    (("ol-mhe.el") org-macs ol)
    (("ol-w3m.el") org-macs ol)
    (("ol-irc.el") org-macs ol)
    (("org-tempo.el") org-macs tempo cl-lib org)
    (("inline.el") macroexp)
    (("sh-script.el") let-alist)
    (("help-macro.el") backquote))
  "File-specific top-level `require' features dropped during replay.
These are narrow load-order shims for files whose dependencies are already
provided by the replay sequence or bootstrap substrate.")

(defvar standalone-source-normalize-elided-provide-features-by-file
  '((("org-element-ast.el") org-element-ast)
    (("org-footnote.el") org-footnote)
    (("org-list.el") org-list)
    (("org-entities.el") org-entities)
    (("org-macro.el") org-macro)
    (("ob-eval.el") ob-eval)
    (("org-faces.el") org-faces)
    (("oc-bibtex.el") oc-bibtex)
    (("oc-natbib.el") oc-natbib)
    (("oc-biblatex.el") oc-biblatex)
    (("help-macro.el") help-macro))
  "File-specific top-level `provide' features dropped during replay.
These features are supplied by the bootstrap substrate so later `require'
forms can still observe them without spending the final vendor form.")

(defvar standalone-source-normalize-dropped-defgroup-symbols
  '(org-footnote
    org-plain-lists
    org-entities)
  "Top-level defgroup symbols dropped because bootstrap does not need UI metadata.")

(defvar standalone-source-normalize-inline-callable-files
  '("org-element-ast.el" "timer-list.el")
  "Files whose top-level inline definition forms are rewritten as callables.")

(defvar standalone-source-normalize-dropped-bundled-defun-files
  '("org-list.el")
  "Files whose bundled callable defuns are fully supplied by bootstrap.")

(defvar standalone-source-normalize-dropped-defsubst-symbols
  '(org-element-properties-resolve
    org-element-set-contents
    org-element-properties-mapc
    org-element-properties-map
    org-element-contents
    org-element--parray
    org-element--plist-property
    org-element-property-raw
    org-element--put-parray
    org-element-put-property
    org-element-put-property-2
    org-element-property
    org-element-property-2
    org-element-parent
    org-item-re
    org-item-beginning-re
    org-entity-get)
  "Top-level inline helper symbols dropped because bootstrap provides a shim.")

(defvar standalone-source-normalize-dropped-defun-symbols
  '(org-element-create
    org-element-copy
    org-element-ast-map
    org-element--properties-mapc
    org-element--deferred-resolve-force-rec
    org-element--deferred-resolve-rec
    org-element-properties-mapc
    org-element-properties-map
    org-element-contents
    org-element--property
    org-element-property
    org-element-property-raw
    org-element-put-property
    org-element-put-property-2
    org-element-parent
    org-footnote-in-valid-context-p
    org-footnote-at-reference-p
    org-footnote-at-definition-p
    org-footnote--allow-reference-p
    org-footnote--clear-footnote-section
    org-footnote--set-label
    org-footnote--collect-references
    org-footnote--collect-definitions
    org-footnote--goto-local-insertion-point
    org-footnote-get-next-reference
    org-footnote-next-reference-or-definition
    org-footnote-goto-definition
    org-footnote-goto-previous-reference
    org-footnote-normalize-label
    org-footnote-get-definition
    org-footnote-all-labels
    org-footnote-unique-label
    org-footnote-new
    org-footnote-create-definition
    org-footnote-delete-references
    org-footnote-delete-definitions
    org-footnote-delete
    org-footnote-renumber-fn:N
    org-footnote-sort
    org-footnote-normalize
    org-footnote-auto-adjust-maybe
    org-footnote-action
    org-element-lineage
    org-element-lineage-map
    org-element-property-inherited
    org-element-adopt
    org-element-extract
    org-element-insert-before
    org-element-set
    org-entities--user-safe-p
    org-entities-create-table
    org-entities-help
    android-read-build-system
    android-read-build-time
    emacs-version
    emacs-repository-version-git
    emacs-repository-version-android
    emacs-repository-get-version
    emacs-repository-branch-android
    emacs-repository-branch-git
    emacs-repository-get-branch
    help--help-screen
    org-macro--makeargs
    org-macro--set-templates
    org-macro--collect-macros
    org-macro-initialize-templates
    org-macro-expand
    org-macro-replace-all
    org-macro-escape-arguments
    org-macro-extract-arguments
    org-macro--get-property
    org-macro--find-keyword-value
    org-macro--find-date
    org-macro--vc-modified-time
    org-macro--counter-initialize
    org-macro--counter-increment
    org-babel-eval-error-notify
    org-babel-eval
    org-babel-eval-read-file
    org-babel--shell-command-on-region
    org-babel--write-temp-buffer-input-file
    org-babel-eval-wipe-error-buffer
    ;; GUI drag-and-drop helpers are not part of the standalone vendor replay
    ;; proof surface and can trip the accumulated persistent REPL envelope.
    dired-dnd-popup-notice
    dired-dnd-do-ask-action
    dired-dnd-handle-local-file
    dired-dnd-handle-file
    ;; Desktop/session restore hooks are outside the current replay proof and
    ;; sit on the same accumulated dired.el boundary as the DnD helpers.
    dired-desktop-save-p
    dired-desktop-buffer-misc-data
    dired-restore-desktop-buffer
    org-babel--get-shell-file-name
    org-cite-bibtex-export-bibliography
    org-cite-bibtex-export-citation
    org-cite-natbib--style-to-command
    org-cite-natbib--build-optional-arguments
    org-cite-natbib--build-arguments
    org-cite-natbib-export-bibliography
    org-cite-natbib-export-citation
    org-cite-natbib-use-package
    org-cite-biblatex--package-options
    org-cite-biblatex--multicite-p
    org-cite-biblatex--atomic-arguments
    org-cite-biblatex--multi-arguments
    org-cite-biblatex--command
    org-cite-biblatex--expand-shortcuts
    org-cite-biblatex-list-styles
    org-cite-biblatex-export-bibliography
    org-cite-biblatex-export-citation
    org-cite-biblatex-prepare-preamble)
  "Top-level `defun' symbols dropped because bootstrap provides a shim.")

(defvar standalone-source-normalize-dropped-defalias-symbols
  '(org-element-adopt-elements
    org-element-extract-element
    org-element-set-element
    org-element-resolve-deferred
    org-list-get-item-begin
    org-list-get-first-item
    version)
  "Top-level `defalias' symbols dropped because bootstrap provides a shim.")

(defvar standalone-source-normalize-dropped-obsolete-alias-symbols
  '(emacs-bzr-version
    emacs-bzr-get-version)
  "Top-level obsolete alias symbols dropped because bootstrap provides shims.")

(defun standalone-source-normalize--synthetic-trailing-forms ()
  "Return synthetic forms appended after the current normalized file."
  (cond
   ((equal standalone-source-normalize-current-file "ol.el")
    '((defvar org-link-doi-server-url "https://doi.org/")
      (defun org-link-doi-open (path arg)
        (ignore path arg))
      (defun org-link-doi-export (path desc backend info)
        (ignore desc backend info)
        (concat org-link-doi-server-url path))
      (provide 'org-link-doi)
      (provide 'ol-doi)
      (defvar org-mhe-search-all-folders nil)
      (defun org-mhe-store-link (&optional interactive?)
        (ignore interactive?))
      (defun org-mhe-open (path arg)
        (ignore path arg))
      (defun org-mhe-get-message-real-folder ()
        nil)
      (defun org-mhe-get-message-folder ()
        nil)
      (defun org-mhe-get-message-num ()
        nil)
      (defun org-mhe-get-header (header)
        (ignore header))
      (defun org-mhe-follow-link (folder article)
        (ignore folder article))
      (provide 'ol-mhe)
      (defun org-w3m-store-link ()
        nil)
      (defun org-w3m-copy-for-org-mode ()
        (interactive)
        nil)
      (defun org-w3m-get-anchor-start ()
        (point))
      (defun org-w3m-get-next-link-start ()
        (point))
      (defun org-w3m-no-next-link-p ()
        t)
      (provide 'ol-w3m)
      (defvar org-irc-client 'erc)
      (defvar org-irc-link-to-logs nil)
      (defun org-irc-visit (link arg)
        (ignore link arg))
      (defun org-irc-parse-link (link)
        (ignore link))
      (defun org-irc-store-link (&optional interactive?)
        (ignore interactive?))
      (defun org-irc-ellipsify-description (string &optional after)
        (ignore after)
        string)
      (defun org-irc-get-current-erc-port ()
        nil)
	      (defun org-irc-export (link description format)
	        (let ((desc (or description link)))
	          (if (eq format 'html)
	              (concat "<a href=\"irc:" link "\">" desc "</a>")
	            nil)))
	      (provide 'ol-irc)))
   ((equal standalone-source-normalize-current-file "org-fold-core.el")
    '((defun org-fold-core-get-folding-spec-from-folding-prop (folding-prop)
        "Return folding spec symbol used for folding property with name FOLDING-PROP."
        (let ((prop-name (symbol-name folding-prop))
              (specs (org-fold-core-folding-spec-list))
              result)
          (while (and specs (null result))
            (let ((spec (car specs)))
              (when (string-match-p (symbol-name spec) prop-name)
                (setq result spec)))
            (setq specs (cdr specs)))
          result))))
	   ((equal standalone-source-normalize-current-file "tempo.el")
	    '((progn
        (defvar tempo-tags nil)
        (defvar tempo-local-tags '((tempo-tags . nil)))
        (defun tempo-add-tag (tag template &optional tag-list)
          (let ((list-symbol (or tag-list 'tempo-tags)))
            (set list-symbol (cons (cons tag template)
                                   (symbol-value list-symbol)))))
        (defun tempo-define-template (name elements &optional tag documentation taglist)
          (ignore documentation)
          (let ((template-name (intern (concat "tempo-template-" name))))
            (set template-name elements)
            (fset template-name 'ignore)
            (if tag (tempo-add-tag tag template-name taglist))
            template-name))
        (defun tempo-insert-template (template on-region)
          (ignore template on-region))
        (defun tempo-use-tag-list (tag-list &optional completion-function)
          (setq tempo-local-tags
                (cons (cons tag-list completion-function) tempo-local-tags)))
        (defun tempo-complete-tag (&optional silent)
          silent)
        (provide 'tempo)
        (defvar org-tempo-tags nil)
        (defvar org-tempo-keywords-alist
          '(("L" . "latex")
            ("H" . "html")
            ("A" . "ascii")
            ("i" . "index")))
        (defun org-tempo-setup ()
          nil)
        (defun org-tempo-add-templates ()
          nil)
        (defun org-tempo-add-block (entry)
          (ignore entry))
        (defun org-tempo-complete-tag (&rest args)
          (ignore args))
        (provide 'org-tempo)
        (fset 'define-inline 'ignore)
        (fset 'inline-quote 'ignore)
        (fset 'inline-letevals 'ignore)
        (fset 'inline-const-p 'ignore)
        (fset 'inline-const-val 'ignore)
        (fset 'inline-error 'ignore)
	        (fset 'inline--do-quote 'ignore)
			(fset 'inline--do-leteval 'ignore)
			(fset 'inline--testconst-p 'ignore)
			(provide 'inline))))
	   (t nil)))

(defun standalone-source-normalize--setq-local (args)
  "Return an expanded form for `(setq-local . ARGS)'.
When ARGS is malformed, leave the original form intact so the normal runtime
error surface is preserved."
  (if (or (not (zerop (% (length args) 2)))
          (let ((rest args)
                bad)
            (while rest
              (unless (symbolp (car rest))
                (setq bad t))
              (setq rest (cddr rest)))
            bad))
      (cons 'setq-local args)
    (let (forms)
      (while args
        (let ((sym (car args))
              (val (cadr args)))
          (push (list 'set
                      (list 'make-local-variable (list 'quote sym))
                      (standalone-source-normalize-form val))
                forms))
        (setq args (cddr args)))
      (setq forms (nreverse forms))
      (if (cdr forms)
          (cons 'progn forms)
        (car forms)))))

(defun standalone-source-normalize--self-evaluating-p (form)
  "Return non-nil when FORM evaluates to itself."
  (or (null form)
      (eq form t)
      (keywordp form)
      (numberp form)
      (stringp form)))

(defun standalone-source-normalize--backquote-datum-expr (datum)
  "Return an expression that reconstructs backquoted DATUM."
  (cond
   ((vectorp datum)
    (cons 'vector
          (mapcar #'standalone-source-normalize--backquote-datum-expr
                  (append datum nil))))
   ((standalone-source-normalize--self-evaluating-p datum) datum)
   (t (list 'quote datum))))

(defun standalone-source-normalize--reader-quote-form-p (form heads)
  "Return non-nil when FORM is a genuine two-element reader quote form.

The Lisp reader always emits backquote/comma/comma-at syntax as an exact
`(HEAD DATUM)' pair -- `\\=`X' reads as `(backquote X)', `,X' reads as
`(comma X)', and `,@X' reads as `(comma-at X)', each with exactly one
trailing element.  A longer list whose CAR merely happens to `eq' one of
HEADS is ordinary code, not reader-quoted data -- for example
`(defmacro backquote (form) DOC BODY)' has `(backquote (form) DOC BODY)'
as its cdr, which shares a head symbol with real backquote syntax but is
not one.  Treating that shape as `(HEAD DATUM)' truncates DOC and BODY,
silently hollowing the definition (Doc 33 item 225).  Requiring the exact
two-element shape keeps the quote-form fast path from misfiring on code
that merely defines or references something literally named `backquote',
`comma', or `comma-at'."
  (and (consp form)
       (memq (car form) heads)
       (consp (cdr form))
       (null (cddr form))))

(defun standalone-source-normalize--backquote-datum (datum)
  "Return DATUM rewritten for standalone evaluation inside backquote."
  (cond
   ((vectorp datum)
    (list '\,
          (standalone-source-normalize--backquote-datum-expr datum)))
   ((consp datum)
    (let ((head (car datum)))
      (cond
       ((standalone-source-normalize--reader-quote-form-p datum '(comma \,))
        (list head (standalone-source-normalize-form (cadr datum))))
       ((standalone-source-normalize--reader-quote-form-p datum '(comma-at \,@))
        (list head (standalone-source-normalize-form (cadr datum))))
       ((standalone-source-normalize--reader-quote-form-p datum '(backquote \`))
        (list head
              (standalone-source-normalize--backquote-datum (cadr datum))))
       (t
        (cons (standalone-source-normalize--backquote-datum (car datum))
              (standalone-source-normalize--backquote-datum (cdr datum)))))))
   (t datum)))

(defun standalone-source-normalize--constant-regexp-opt-p (form)
  "Return non-nil when FORM is `regexp-opt' applied to literal arguments.
The first argument must be a quoted proper list of strings; each optional
argument must be nil, t or a quoted symbol."
  (and (eq (car-safe form) 'regexp-opt)
       (proper-list-p form)
       (<= 2 (length form) 4)
       (eq (car-safe (cadr form)) 'quote)
       (proper-list-p (cadr (cadr form)))
       (cadr (cadr form))
       (not (memq nil (mapcar #'stringp (cadr (cadr form)))))
       (not (memq nil
                  (mapcar (lambda (arg)
                            (and (or (memq arg '(nil t))
                                     (and (eq (car-safe arg) 'quote)
                                          (symbolp (car-safe (cdr arg)))
                                          (null (cddr arg))))
                                 t))
                          (cddr form))))))

(defun standalone-source-normalize-form (form)
  "Return FORM rewritten for standalone NeLisp evaluation.
Quoted data is preserved.  Code positions are walked recursively."
  (cond
   ((consp form)
    (cond
     ((eq (car form) 'quote) form)
     ((and (equal standalone-source-normalize-current-file "advice.el")
           (equal form '(lambda (_form) around-form)))
      'around-form)
     ((standalone-source-normalize--reader-quote-form-p form '(backquote \`))
      (list (car form)
            (standalone-source-normalize--backquote-datum (cadr form))))
     ((eq (car form) 'setq-local)
      (standalone-source-normalize--setq-local (cdr form)))
     ((standalone-source-normalize--constant-regexp-opt-p form)
      ;; `regexp-opt' is pure, so a call on literal arguments is folded to
      ;; its string on the bundling host.  Interpreting it at every
      ;; bootstrap cost 9.8 s for comint.el's password prompt list alone.
      (apply #'regexp-opt (cadr (cadr form))
             (mapcar (lambda (arg) (if (consp arg) (cadr arg) arg)) (cddr form))))
     (t
      (cons (standalone-source-normalize-form (car form))
            (standalone-source-normalize-form (cdr form))))))
   ((vectorp form)
    (apply #'vector
           (mapcar #'standalone-source-normalize-form (append form nil))))
   (t form)))

(defun standalone-source-normalize--expr-for-value (value)
  "Return an expression that evaluates to VALUE."
  (if (standalone-source-normalize--self-evaluating-p value)
      value
    (list 'quote value)))

(defun standalone-source-normalize--quoted-hash-table-defconst-p (form)
  "Return non-nil when FORM is `(defconst NAME '#s(hash-table ...))'."
  (and (consp form)
       (eq (car form) 'defconst)
       (symbolp (cadr form))
       (let ((value-form (caddr form)))
         (and (consp value-form)
              (eq (car value-form) 'quote)
              (hash-table-p (cadr value-form))))))

(defun standalone-source-normalize--elided-defconst-form (form)
  "Return a lightweight standalone binding for elided DEFCONST FORM."
  (let* ((symbol (cadr form))
         (value-form (caddr form))
         (value (and (consp value-form)
                     (eq (car value-form) 'quote)
                     (cadr value-form)))
         (replacement
          (if (hash-table-p value)
              (list 'make-hash-table
                    :test
                    (list 'quote (hash-table-test value)))
            nil)))
    (list 'progn
          (list 'setq symbol replacement)
          (list 'quote symbol))))

(defun standalone-source-normalize--hash-table-defconst-forms (form)
  "Return standalone forms for a quoted hash-table DEFCONST FORM.
Generated vendor files can contain very large `#s(hash-table ...)' literals.
The standalone reader/evaluator path is more stable when those are materialized
as many small `puthash' forms."
  (let* ((name (cadr form))
         (table (cadr (caddr form)))
         (test (hash-table-test table))
         (forms (list (list 'setq
                            name
                            (list 'make-hash-table
                                  :test
                                  (list 'quote test))))))
    (maphash
     (lambda (key value)
       (push (list 'puthash
                   (standalone-source-normalize--expr-for-value key)
                   (standalone-source-normalize--expr-for-value value)
                   name)
             forms))
     table)
    (nreverse forms)))

(defun standalone-source-normalize--defcustom-form (form)
  "Return a lightweight standalone form for top-level DEFCUSTOM FORM."
  (let* ((symbol (cadr form))
         (standard (standalone-source-normalize-form (caddr form)))
         ;; Keep the declared type: a few vendor consumers (notably Tramp)
         ;; query `custom-type' at runtime to derive accepted values.  The
         ;; rest of the Custom UI metadata remains elided to keep bootstrap
         ;; replay bounded.
         (type (plist-get (nthcdr 4 form) :type)))
    (append
     (list
      'progn
      ;; Custom documentation is UI/help metadata.  Keep the binding while
      ;; avoiding large docstrings in files such as org.el.
      (list 'defvar symbol standard nil)
      (list 'put
            (list 'quote symbol)
            ''standard-value
            (list 'list (list 'quote standard)))
      (list 'put (list 'quote symbol) ''custom-args t))
     (when type
       (list (list 'put (list 'quote symbol) ''custom-type type)))
     (list (list 'quote symbol)))))

(defun standalone-source-normalize--defgroup-form (form)
  "Return a lightweight standalone form for top-level DEFGROUP FORM."
  (let ((symbol (cadr form)))
    (list
     'progn
     ;; Do NOT seed `custom-group' with `t': it is the member LIST that
     ;; `custom-add-to-group' `nconc's onto, and `(nconc t ...)' signalled
     ;; (wrong-type-argument listp t) at the magit bundle's first
     ;; (custom-add-to-group 'magit-faces ...).  Group existence stays
     ;; marked by `custom-args'.
     (list 'put (list 'quote symbol) ''custom-args t)
     (list 'quote symbol))))

(defun standalone-source-normalize--defface-form (form)
  "Return a lightweight standalone form for top-level DEFFACE FORM."
  (let ((symbol (cadr form)))
    (list
     'progn
     (list 'emacs-faces-make-face (list 'quote symbol))
     (list 'quote symbol))))

(defun standalone-source-normalize--defcustom-binding-form (form)
  "Return a plain binding replacement for top-level DEFCUSTOM FORM."
  (list 'defvar
        (cadr form)
        (standalone-source-normalize-form (caddr form))))

(defun standalone-source-normalize--keymap-defvar-let-p (form)
  "Return non-nil when FORM is a split-safe keymap DEFVAR initializer."
  (and (consp form)
       (eq (car form) 'defvar)
       (symbolp (cadr form))
       (let ((value-form (caddr form)))
         (and (consp value-form)
              (eq (car value-form) 'let)
              (equal (cadr value-form) '((map (make-sparse-keymap))))
              (let ((body (cddr value-form)))
                (and body
                     (eq (car (last body)) 'map)
                     (catch 'unsafe
                       (dolist (entry (butlast body) t)
                         (unless
                             (and (consp entry)
                                  (memq (car entry)
                                        '(define-key set-keymap-parent))
                                  (eq (cadr entry) 'map))
                           (throw 'unsafe nil))))))))))

(defun standalone-source-normalize--keymap-defvar-let-forms (form)
  "Split top-level keymap DEFVAR FORM into smaller replay forms."
  (let* ((name (cadr form))
         (body (cddr (caddr form)))
         (actions (butlast body)))
    (cons (list 'defvar name '(make-sparse-keymap))
          (mapcar
           (lambda (entry)
             (standalone-source-normalize-form
              (cons (car entry) (cons name (cddr entry)))))
           actions))))

(defun standalone-source-normalize--org-set-tag-faces-form ()
  "Return a standalone-safe callable replacement for `org-set-tag-faces'."
  '(fset
    'org-set-tag-faces
    'ignore))

(defun standalone-source-normalize--advice-substitute-tree-form ()
  "Return a standalone-safe replacement for advice.el's `ad-substitute-tree'."
  '(defun ad-substitute-tree (sUbTrEe-TeSt fUnCtIoN tReE)
     "Substitute qualifying subTREEs with FUNCTION(subTREE) or a direct value."
     (cond
     ((consp tReE)
       (cons (if (funcall sUbTrEe-TeSt (car tReE))
                 (if (and (consp fUnCtIoN)
                          (memq (car fUnCtIoN) '(lambda closure)))
                     (funcall fUnCtIoN (car tReE))
                   fUnCtIoN)
               (if (consp (car tReE))
                   (ad-substitute-tree sUbTrEe-TeSt fUnCtIoN (car tReE))
                 (car tReE)))
             (ad-substitute-tree sUbTrEe-TeSt fUnCtIoN (cdr tReE))))
      ((funcall sUbTrEe-TeSt tReE)
      (if (and (consp fUnCtIoN)
                (memq (car fUnCtIoN) '(lambda closure)))
           (funcall fUnCtIoN tReE)
         fUnCtIoN))
      (t tReE))))

(defun standalone-source-normalize--advice-defadvice-form ()
  "Return a standalone-safe replacement for advice.el's `defadvice' macro."
  '(defmacro defadvice (&rest whole)
     (let* ((function (car whole))
            (args (car (cdr whole)))
            (body (cdr (cdr whole))))
      (if (not (ad-name-p function))
          (error "defadvice: Invalid function name: %s" function))
       (let* ((class (car args))
              (name (if (not (ad-class-p class))
                        (error "defadvice: Invalid advice class: %s" class)
                      (nth 1 args)))
              (position (if (not (ad-name-p name))
                            (error "defadvice: Invalid advice name: %s" name)
                          (setq args (nthcdr 2 args))
                          (if (ad-position-p (car args))
                              (prog1 (car args)
                                (setq args (cdr args))))))
              (arglist (if (listp (car args))
                           (prog1 (car args)
                             (setq args (cdr args)))))
              (flags
               (mapcar
                (lambda (flag)
                  (let ((completion
                         (try-completion (symbol-name flag) ad-defadvice-flags)))
                    (cond ((eq completion t) flag)
                          ((member completion ad-defadvice-flags)
                           (intern completion))
                          (t
                           (error "defadvice: Invalid or ambiguous flag: %s"
                                  flag)))))
                args))
              (advice (ad-make-advice
                       name
                       (memq 'protect flags)
                       (not (memq 'disable flags))
                       (append (list 'advice 'lambda arglist) body)))
              (preactivation (if (memq 'preactivate flags)
                                 (ad-preactivate-advice
                                  function advice class position))))
         (append
          (list 'progn
                (list 'ad-add-advice
                      (list 'quote function)
                      (list 'quote advice)
                      (list 'quote class)
                      (list 'quote position)))
          (if preactivation
              (list
               (list 'ad-set-cache
                     (list 'quote function)
                     (cond ((macrop (car preactivation))
                            (list 'ad-macrofy
                                  (list 'function
                                        (ad-lambdafy (car preactivation)))))
                           (t
                            (list 'function
                                  (car preactivation))))
                     (list 'quote (car (cdr preactivation)))))
            nil)
          (if (memq 'activate flags)
              (list
               (list 'ad-activate
                     (list 'quote function)
                     (if (memq 'compile flags) t nil)))
            nil)
          (list (list 'quote function)))))))

(defun standalone-source-normalize--defalias-function-symbol-p (form)
  "Return non-nil when FORM is `(defalias NAME #'SYMBOL ...)' or quoted."
  (and (consp form)
       (eq (car form) 'defalias)
       (let ((definition (caddr form)))
         (or (and (consp definition)
                  (eq (car definition) 'function)
                  (symbolp (cadr definition)))
             (standalone-source-normalize--quoted-symbol definition)))))

(defun standalone-source-normalize--defalias-function-symbol-form (form)
  "Return FORM with a symbol definition rewritten to a standalone-safe form."
  (let* ((name (standalone-source-normalize--quoted-symbol (cadr form)))
         (definition (caddr form))
         (target (or (and (consp definition)
                          (eq (car definition) 'function)
                          (cadr definition))
                     (standalone-source-normalize--quoted-symbol definition)))
         (forward
          (and (symbolp name)
               (symbolp target)
               (eq (cdr (assq name
                              standalone-source-normalize-forward-defalias-symbols))
                   target))))
    (if forward
        (list
         'defun
         name
         '(&rest args)
         (list 'apply (list 'quote target) 'args))
      (append
       (list 'defalias
             (standalone-source-normalize-form (cadr form))
             (list 'quote target))
       (mapcar #'standalone-source-normalize-form (cdddr form))))))

(defun standalone-source-normalize--quoted-symbol (form)
  "Return FORM's quoted symbol value, or nil."
  (and (consp form)
       (eq (car form) 'quote)
       (symbolp (cadr form))
       (cadr form)))

(defun standalone-source-normalize--def-edebug-elem-spec-form (form)
  "Return FORM as a direct Edebug element-spec property installation."
  (list 'put
        (standalone-source-normalize-form (cadr form))
        ''edebug-elem-spec
        (standalone-source-normalize-form (caddr form))))

(defun standalone-source-normalize--bundled-ignore-defalias-p (form)
  "Return non-nil when FORM aliases a symbol covered by an ignore bundle."
  (and (consp form)
       (eq (car form) 'defalias)
       (let ((name (standalone-source-normalize--quoted-symbol (cadr form))))
         (and name
              (standalone-source-normalize--bundled-ignore-defun-group
               name)))))

(defun standalone-source-normalize--dropped-add-to-list-p (form)
  "Return non-nil when top-level FORM is a dropped replay-only registration."
  (equal form
         '(add-to-list 'desktop-buffer-mode-handlers
                       '(dired-mode . dired-restore-desktop-buffer))))

(defun standalone-source-normalize--dropped-org-mark-ring-form-p (form)
  "Return non-nil when FORM initializes Org's interactive mark ring."
  (member form
          '((dotimes (_ org-mark-ring-length)
              (push (make-marker) org-mark-ring))
            (setcdr (nthcdr (1- org-mark-ring-length) org-mark-ring)
                    org-mark-ring))))

(defun standalone-source-normalize--defun-form (form)
  "Return FORM with its docstring dropped for standalone replay."
  (append
   (list 'defun
         (cadr form)
         (standalone-source-normalize-form (caddr form)))
   (mapcar #'standalone-source-normalize-form (cddddr form))))

(defun standalone-source-normalize--defsubst-form (form)
  "Return top-level DEFSUBST FORM as a callable `defun' form."
  (standalone-source-normalize--defun-form
   (cons 'defun (cdr form))))

(defun standalone-source-normalize--define-inline-form (form)
  "Return top-level DEFINE-INLINE FORM as a callable stub.
The real `define-inline' macro installs compiler-macro machinery around a
function definition.  Standalone replay only needs the runtime callable shape,
and the inline-only helper forms in BODY are not valid ordinary runtime code."
  (let ((symbol (cadr form))
        (args (standalone-source-normalize-form (caddr form))))
    (list 'defun symbol args nil)))

(defun standalone-source-normalize--printed-size (form)
  "Return the printed character size of FORM."
  (let ((print-escape-newlines t)
        (print-quoted nil))
    (length (prin1-to-string form))))

(defun standalone-source-normalize-escape-printed-controls (printed)
  "Return PRINTED with raw low control characters reader-escaped.

Measured on NeLisp v1.1.0+1, printing a form containing the unibyte payload
(13 9 3 225) left codes 13, 9, and 3 raw while already spelling byte 225 as
`\\341'.  GNU Emacs 30.1 printed the same payload as `\\15\\11\\3\\341'.
Supply the missing low-control escaping without changing printable or already
escaped text."
  (let ((i 0)
        (n (length printed))
        (pieces nil))
    (while (< i n)
      (let ((ch (aref printed i)))
        (push (cond
               ((= ch ?\n) "\\n")
               ((or (< ch 32) (= ch 127)) (format "\\%o" ch))
               (t (string ch)))
              pieces))
      (setq i (1+ i)))
    (apply #'concat (nreverse pieces))))

(defun standalone-source-normalize-read-source-forms (source)
  "Return every top-level form read from SOURCE in source order.

NeLisp v1.1.0+1's native reader decoded `\\15\\11\\3\\341' to the
unibyte codes (13 9 3 225), while its Lisp-level `read-from-string' returned
the digit codes (49 53 49 49 51 51 52 49).  Prefer the native reader when it
is available; GNU Emacs and older runtimes retain the ordinary buffer reader."
  (if (fboundp 'nelisp--read-all-from-string-native)
      (nelisp--read-all-from-string-native source)
    (with-temp-buffer
      (insert source)
      (goto-char (point-min))
      (let (forms)
        (condition-case nil
            (while t
              (push (read (current-buffer)) forms))
          (end-of-file nil))
        (nreverse forms)))))

(defun standalone-source-normalize-read-source-form (source)
  "Return the first top-level form read from SOURCE."
  (car (standalone-source-normalize-read-source-forms source)))

(defun standalone-source-normalize--force-retain-defun-p (symbol)
  "Return non-nil when SYMBOL's body must survive source normalization."
  (or (memq symbol standalone-source-normalize-force-retain-defun-symbols)
      (and (eq symbol 'insert-directory)
           (equal standalone-source-normalize-current-file
                  "emacs-files-gnu.el"))))

(defun standalone-source-normalize--large-defun-p (form)
  "Return non-nil when top-level defun FORM should be body-elided."
  (and (consp form)
       (eq (car form) 'defun)
       (symbolp (cadr form))
       (listp (caddr form))
       (not (standalone-source-normalize--force-retain-defun-p (cadr form)))
       (not (memq (cadr form)
                  standalone-source-normalize-retained-large-defun-symbols))
       (or (memq (cadr form)
                 standalone-source-normalize-unmarked-elided-defun-symbols)
           (memq (cadr form)
                 standalone-source-normalize-elided-defun-symbols)
           (> (standalone-source-normalize--printed-size form)
              standalone-source-normalize-large-defun-character-limit))))

(defun standalone-source-normalize--defun-interactive-form (form)
  "Return FORM's leading `interactive' form, or nil.
Handles the normal defun body shape with an optional docstring and
`declare' forms before `interactive'."
  (let ((body (cdddr form)))
    (when (stringp (car body))
      (setq body (cdr body)))
    (while (and (consp (car body))
                (eq (caar body) 'declare))
      (setq body (cdr body)))
    (and (consp (car body))
         (eq (caar body) 'interactive)
         (standalone-source-normalize-form (car body)))))

(defun standalone-source-normalize--large-defun-form (form)
  "Return a guarded standalone placeholder for large top-level FORM.
An implementation already installed by the reusable substrate must win over
diagnostic replay elision.  When no implementation exists, install a callable
placeholder that reports the missing body instead of silently returning nil."
  (let ((symbol (cadr form))
        (args (standalone-source-normalize-form (caddr form)))
        (interactive-form (standalone-source-normalize--defun-interactive-form
                           form)))
    (if (memq symbol standalone-source-normalize-unmarked-elided-defun-symbols)
        (list 'progn
              (list 'fset
                    (list 'quote symbol)
                    ''ignore)
              (list 'quote symbol))
      (list
       'progn
       (list
        'if
        (list 'fboundp (list 'quote symbol))
        (list 'quote symbol)
        (append (list 'defun symbol args)
                (if interactive-form
                    (list interactive-form
                          (list 'error
                                (format "Standalone source body elided: %s"
                                        symbol)))
                  (list
                   (list 'error
                         (format "Standalone source body elided: %s"
                                 symbol))))))
       (list 'put
             (list 'quote symbol)
             ''standalone-source-elided-body
             t)
       (list 'quote symbol)))))

(defun standalone-source-normalize--macroexp-guarded-defun-form (form)
  "Return vendor macroexp FORM guarded by an existing standalone owner."
  (let ((symbol (cadr form)))
    (list 'if
          (list 'fboundp (list 'quote symbol))
          (list 'quote symbol)
          (standalone-source-normalize--defun-form form))))

(defun standalone-source-normalize--macroexp-expand-all-form ()
  "Return the lightweight standalone `macroexp--expand-all' adapter."
  '(defun macroexp--expand-all (form)
     (macroexpand-all form macroexpand-all-environment)))

(defun standalone-source-normalize--bundled-ignore-defun-group (symbol)
  "Return the bundled ignore-defun group containing SYMBOL, or nil."
  (when standalone-source-normalize-enable-bundled-ignore-defuns
    (catch 'found
      (dolist (group standalone-source-normalize-bundled-ignore-defun-groups)
        (when (memq symbol group)
          (throw 'found group)))
      nil)))

(defun standalone-source-normalize--bundled-ignore-defun-form (group)
  "Return a single form that aliases every symbol in GROUP to `ignore'."
  (append
   (list 'progn)
   (mapcar (lambda (symbol)
             (list 'fset (list 'quote symbol) ''ignore))
           group)
   (list (list 'quote (car group)))))

(defun standalone-source-normalize--require-feature (form)
  "Return the required feature symbol from top-level REQUIRE FORM, or nil."
  (and (consp form)
       (eq (car form) 'require)
       (consp (cdr form))
       (consp (cadr form))
       (eq (caadr form) 'quote)
       (symbolp (cadadr form))
       (cadadr form)))

(defun standalone-source-normalize--elided-require-p (form)
  "Return non-nil when top-level REQUIRE FORM is elided for the current file."
  (let ((feature (standalone-source-normalize--require-feature form)))
    (and feature
         standalone-source-normalize-current-file
         (catch 'found
           (dolist (entry standalone-source-normalize-elided-require-features-by-file)
             (when (and (member standalone-source-normalize-current-file
                                (car entry))
                        (memq feature (cdr entry)))
               (throw 'found t)))
           nil))))

(defun standalone-source-normalize--provide-feature (form)
  "Return the provided feature symbol from top-level PROVIDE FORM, or nil."
  (and (consp form)
       (eq (car form) 'provide)
       (consp (cdr form))
       (consp (cadr form))
       (eq (caadr form) 'quote)
       (symbolp (cadadr form))
       (cadadr form)))

(defun standalone-source-normalize--elided-provide-p (form)
  "Return non-nil when top-level PROVIDE FORM is elided for the current file."
  (let ((feature (standalone-source-normalize--provide-feature form)))
    (and feature
         standalone-source-normalize-current-file
         (catch 'found
           (dolist (entry standalone-source-normalize-elided-provide-features-by-file)
             (when (and (member standalone-source-normalize-current-file
                                (car entry))
                        (memq feature (cdr entry)))
               (throw 'found t)))
           nil))))

(defun standalone-source-normalize--inline-callable-file-p ()
  "Return non-nil when inline definition forms should become callables."
  (and standalone-source-normalize-current-file
       (member standalone-source-normalize-current-file
               standalone-source-normalize-inline-callable-files)))

(defun standalone-source-normalize--cc-bytecomp-load-p (form)
  "Return non-nil when FORM contains a runtime CC bytecomp load.
The upstream CC Mode files wrap their initial `(load \"cc-bytecomp\" nil t)'
in `eval-when-compile', but standalone replay still needs that macro
definition before the following `cc-require-when-compile' form."
  (cond
   ((not (consp form)) nil)
   ((memq (car form) '(quote function)) nil)
   ((and (eq (car form) 'load)
         (stringp (cadr form))
         (string= (cadr form) "cc-bytecomp"))
    t)
   (t
    (or (standalone-source-normalize--cc-bytecomp-load-p (car form))
        (standalone-source-normalize--cc-bytecomp-load-p (cdr form))))))

(defun standalone-source-normalize--cc-require-form (form)
  "Return a direct REQUIRE form for a narrow CC dependency wrapper.
Only the wrapper head and its single argument are recognized; the argument
itself remains an expression so dynamic CC feature selection keeps its
runtime meaning."
  (and (consp form)
       (memq (car form) '(cc-require cc-require-when-compile
                          cc-external-require))
       (consp (cdr form))
       (null (cddr form))
       (list 'require (standalone-source-normalize-form (cadr form)))))

(defun standalone-source-normalize-top-level-forms (form)
  "Return normalized standalone top-level forms for FORM."
  (cond
   ((and standalone-source-normalize-current-file
         (member standalone-source-normalize-current-file
                 standalone-source-normalize-dropped-source-files))
    nil)
   ((standalone-source-normalize--dropped-add-to-list-p form)
    nil)
   ((standalone-source-normalize--dropped-org-mark-ring-form-p form)
    nil)
   ;; Some files have dependency `require' forms that are already satisfied by
   ;; replay order/bootstrap but fail after long cumulative standalone loads.
   ;; Keep this file-scoped so earlier files can still execute runtime requires.
   ((standalone-source-normalize--elided-require-p form)
    nil)
   ((standalone-source-normalize--elided-provide-p form)
    nil)
   ;; CC Mode's wrappers add compiler-only setup around a runtime dependency.
   ;; Preserve the dependency itself while removing that setup.
   ((and (consp form)
         (memq (car form) '(cc-require cc-require-when-compile
                            cc-external-require)))
    (let ((require-form (standalone-source-normalize--cc-require-form form)))
      (and require-form (list require-form))))
   ;; These declarations only silence the byte compiler and have no
   ;; standalone runtime effect.
   ((and (consp form)
         (memq (car form) '(cc-bytecomp-defvar cc-bytecomp-defun)))
    nil)
   ;; Org version assertions are load-time guards.  Standalone replay loads
   ;; the vendored files in a fixed order and does not need to spend runtime
   ;; forms checking the package version at every Org subsystem boundary.
   ((and (consp form)
         (eq (car form) 'org-assert-version)
         (null (cdr form)))
    nil)
   ;; `declare-function' is a byte-compiler hint with no runtime effect.
   ;; Dropping top-level instances avoids spending standalone evaluator
   ;; forms on large declaration runs in files such as org-cycle.el.
   ((and (consp form) (eq (car form) 'declare-function))
    nil)
   ((and (consp form)
         (eq (car form) 'def-edebug-elem-spec)
         (consp (cdr form))
         (consp (cddr form)))
    (list (standalone-source-normalize--def-edebug-elem-spec-form form)))
   ;; CC Mode's compile-time bootstrap is also required by the interpreted
   ;; runtime: it defines `cc-require-when-compile' used immediately after
   ;; the wrapper.  Retain only that narrow load-bearing shape, unwrapped.
   ((and (consp form)
         (eq (car form) 'eval-when-compile)
         (standalone-source-normalize--cc-bytecomp-load-p (cdr form)))
    (mapcar #'standalone-source-normalize-form (cdr form)))
   ;; Other top-level `eval-when-compile' forms are byte/compiler-only.  The
   ;; standalone loader has no byte compiler, so dropping them avoids pulling
   ;; in irrelevant compile-time dependencies.  Definitions inside are kept:
   ;; loading GNU source evaluates the body, and later functions of the same
   ;; file use those macros unexpanded (compile.el's `compilation-assq').
   ((and (consp form) (eq (car form) 'eval-when-compile))
    (let ((out nil))
      (dolist (sub (cdr form))
        (when (and (consp sub)
                   (memq (car sub) '(defmacro defun defsubst define-inline
                                     defconst defvar)))
          (push (standalone-source-normalize-form sub) out)))
      (nreverse out)))
   ;; `calendar.el' later passes the two popup menu variables defined by
   ;; cal-menu.el to `easy-menu-binding'.  Keep those symbols bound even
   ;; though standalone replay intentionally drops the actual UI menu wiring.
   ((and (consp form)
         (eq (car form) 'easy-menu-define)
         (equal standalone-source-normalize-current-file "cal-menu.el")
         (symbolp (cadr form)))
    (list (list 'defvar (cadr form) nil)))
   ;; S2 coverage batch 5 (2026-09-28): `replace.el's `occur-mode-map' and
   ;; `occur-edit-mode-map' defvars (kept -- they are ordinary keymaps, not
   ;; menu wiring) each reference `occur-menu-map' via `bindings--define-
   ;; key', so unconditionally dropping `(easy-menu-define occur-menu-map
   ;; ...)' below left it void and signalled `void-variable' the first time
   ;; either keymap defvar ran.  Same fix as the `cal-menu.el' case just
   ;; above: keep the symbol bound, drop the actual menu wiring.
   ((and (consp form)
         (eq (car form) 'easy-menu-define)
         (equal standalone-source-normalize-current-file "replace.el")
         (symbolp (cadr form)))
    (list (list 'defvar (cadr form) nil)))
   ;; GNU dired.el's five menus build `dired-mode-map's [menu-bar ...]
   ;; sub-keymaps, which GNU woman.el (and other Dired extensions) extend
   ;; with `define-key-after' when they load; keep them as GNU does.
   ((and (consp form)
         (eq (car form) 'easy-menu-define)
         (equal standalone-source-normalize-current-file "dired.el"))
    (list (standalone-source-normalize-form form)))
   ;; Key/menu declarations are UI wiring, not callable runtime definitions.
   ;; They appear in long contiguous runs in files such as org-agenda.el and
   ;; add substantial load pressure in standalone replay.
   ((and (consp form)
         (memq (car form) '(org-defkey easy-menu-define)))
    nil)
   ((and (consp form)
         (eq (car form) 'define-key)
         (equal standalone-source-normalize-current-file "files.el")
         (memq (cadr form) '(ctl-x-map ctl-x-4-map ctl-x-5-map esc-map)))
    nil)
   ((and (consp form)
         (eq (car form) 'define-key)
         (equal standalone-source-normalize-current-file "window.el")
         (memq (cadr form) '(global-map ctl-x-map ctl-x-4-map)))
    nil)
   ((and (consp form)
         (eq (car form) 'org-cite-register-processor)
         (member standalone-source-normalize-current-file
                 '("oc-bibtex.el" "oc-natbib.el" "oc-biblatex.el")))
    nil)
   ;; `(defvar SYMBOL)' declares a dynamically scoped variable without
   ;; binding it.  Standalone vendor replay does not model special-variable
   ;; declarations, so this is runtime-equivalent to a no-op.
   ((and (consp form)
         (eq (car form) 'defvar)
         (symbolp (cadr form))
         (memq (cadr form)
               standalone-source-normalize-dropped-defvar-symbols))
    nil)
   ;; A bare `(defvar SYMBOL)' is kept: the standalone evaluator makes
   ;; SYMBOL dynamically scoped for the forms after it, as GNU does, and
   ;; code relies on it.  GNU ielm.el's `(let (ielm-input) (comint-send-input)
   ;; ...)' only sees the value `ielm-input-sender' sets through it.
   ((and (equal standalone-source-normalize-current-file "xterm.el")
         (standalone-source-normalize--keymap-defvar-let-p form))
    (standalone-source-normalize--keymap-defvar-let-forms form))
   ;; Variable docstrings do not affect runtime callability and can tip large
   ;; replay prefixes over the standalone evaluator's current envelope.
   ((and (consp form)
         (eq (car form) 'defvar)
         (symbolp (cadr form))
         (consp (cddr form))
         (stringp (cadddr form)))
    (list (list 'defvar
                (cadr form)
                (standalone-source-normalize-form (caddr form)))))
   ;; Buffer-local declarations are load-time metadata.  Standalone replay only
   ;; needs the binding and should avoid the extra make-variable-buffer-local
   ;; call after long vendor prefixes.
   ((and (consp form)
         (eq (car form) 'defvar-local)
         (symbolp (cadr form))
         (consp (cddr form))
         (memq (cadr form)
               standalone-source-normalize-dropped-defvar-symbols))
    (list (list 'defvar
                (cadr form)
                (standalone-source-normalize-form (caddr form)))))
   ((and (consp form)
         (eq (car form) 'defvar-local)
         (symbolp (cadr form))
         (consp (cddr form))
         (equal standalone-source-normalize-current-file "tempo.el"))
    (list (list 'defvar
                (cadr form)
                (standalone-source-normalize-form (caddr form)))))
   ((and (consp form)
         (eq (car form) 'defconst)
         (symbolp (cadr form))
         (memq (cadr form)
               standalone-source-normalize-dropped-defconst-symbols))
    nil)
   ((and (consp form)
         (eq (car form) 'defconst)
         (symbolp (cadr form))
         (memq (cadr form)
               standalone-source-normalize-elided-defconst-symbols))
    (list (standalone-source-normalize--elided-defconst-form form)))
   ((standalone-source-normalize--quoted-hash-table-defconst-p form)
    (standalone-source-normalize--hash-table-defconst-forms form))
   ;; Custom declarations often carry very large UI metadata.  For standalone
   ;; replay, the variable binding and a small marker are enough; retaining
   ;; the full :type tree can exhaust the pure evaluator on large subsystems.
   ((and (consp form)
         (eq (car form) 'defcustom)
         (symbolp (cadr form))
         (memq (cadr form)
               standalone-source-normalize-dropped-defcustom-symbols))
    nil)
   ((and (consp form)
         (eq (car form) 'defcustom)
         (symbolp (cadr form))
         (memq (cadr form)
               standalone-source-normalize-lightweight-defcustom-symbols))
    (list (standalone-source-normalize--defcustom-binding-form form)))
   ((and (consp form)
         (eq (car form) 'defcustom)
         (symbolp (cadr form))
         (consp (cddr form))
         (consp (cdddr form)))
    (list (standalone-source-normalize--defcustom-form form)))
   ((and (consp form)
         (eq (car form) 'defface)
         (symbolp (cadr form))
         (memq (cadr form)
               standalone-source-normalize-dropped-defface-symbols))
    nil)
   ((and (consp form)
         (eq (car form) 'defface)
         (symbolp (cadr form)))
    (list (standalone-source-normalize--defface-form form)))
   ((and (consp form)
         (eq (car form) 'define-minor-mode)
         (symbolp (cadr form))
         (memq (cadr form)
               standalone-source-normalize-dropped-define-minor-mode-symbols))
    nil)
   ;; Keep the standalone bridge `define-derived-mode' macro active during
   ;; vendor replay.  The vendored `derived.el' macro body is a backquote
   ;; template, and upstream Org mode activation regresses to a silent no-op
   ;; when that macro overrides the bridge version inside the standalone reader.
   ((and (equal standalone-source-normalize-current-file "derived.el")
         (consp form)
         (eq (car form) 'defmacro)
         (eq (cadr form) 'define-derived-mode))
    nil)
   ((and (consp form)
         (eq (car form) 'defmacro)
         (symbolp (cadr form))
         (memq (cadr form)
               standalone-source-normalize-dropped-defmacro-symbols))
    nil)
   ;; `defgroup' is UI metadata.  Preserve a marker while dropping the large
   ;; group/member plist payload in standalone replay.
   ((and (consp form)
         (eq (car form) 'defgroup)
         (symbolp (cadr form)))
   (if (memq (cadr form)
              standalone-source-normalize-dropped-defgroup-symbols)
        nil
      (list (standalone-source-normalize--defgroup-form form))))
   ;; If an alias is covered by a later callable ignore bundle, drop the
   ;; standalone `defalias' form and let the bundle install the function cell.
   ((standalone-source-normalize--bundled-ignore-defalias-p form)
    nil)
   ((and (consp form)
         (memq (car form) '(define-obsolete-function-alias
                            define-obsolete-variable-alias))
         (memq (standalone-source-normalize--quoted-symbol (cadr form))
               standalone-source-normalize-dropped-obsolete-alias-symbols))
    nil)
   ((and (consp form)
         (eq (car form) 'defalias)
         (memq (standalone-source-normalize--quoted-symbol (cadr form))
               standalone-source-normalize-dropped-defalias-symbols))
    nil)
   ((and (consp form)
         (memq (car form) '(defun defsubst))
         (symbolp (cadr form))
         (member standalone-source-normalize-current-file
                 standalone-source-normalize-dropped-bundled-defun-files)
         (standalone-source-normalize--bundled-ignore-defun-group
          (cadr form)))
    nil)
   ;; For symbol forwarding aliases, `#'SYMBOL' and `'SYMBOL' are equivalent
   ;; in Emacs.  The latter avoids resolving the old function cell during
   ;; standalone replay, which keeps large files from tripping over unrelated
   ;; function-object details in the aliased definition.
   ((standalone-source-normalize--defalias-function-symbol-p form)
    (list (standalone-source-normalize--defalias-function-symbol-form form)))
   ((and (consp form)
         (eq (car form) 'defsubst)
         (symbolp (cadr form))
         (let ((group (standalone-source-normalize--bundled-ignore-defun-group
                       (cadr form))))
           (and group (not (eq (cadr form) (car group))))))
    nil)
   ((and (consp form)
         (eq (car form) 'define-inline)
         (symbolp (cadr form))
         (memq (cadr form)
               standalone-source-normalize-dropped-defsubst-symbols))
    nil)
   ((and (consp form)
         (eq (car form) 'gv-define-setter))
    nil)
   ((and (consp form)
         (eq (car form) 'defsubst)
         (symbolp (cadr form))
         (memq (cadr form)
               standalone-source-normalize-dropped-defsubst-symbols))
   nil)
   ((and (consp form)
         (eq (car form) 'defun)
         (symbolp (cadr form))
         (equal standalone-source-normalize-current-file "advice.el")
         (eq (cadr form) 'ad-substitute-tree))
    (list (standalone-source-normalize--advice-substitute-tree-form)))
   ;; The standalone prelude owns the macro function-cell representation and
   ;; its pure recursive expander.  GNU macroexp.el's public definitions assume
   ;; host internals and must not replace those owners during replay.
   ((and (consp form)
         (eq (car form) 'defun)
         (symbolp (cadr form))
         (equal standalone-source-normalize-current-file "macroexp.el")
         (memq (cadr form) '(macroexpand-1 macroexpand-all)))
    (list (standalone-source-normalize--macroexp-guarded-defun-form form)))
   ;; org.el eagerly loads its generated org-loaddefs autoload bundle
   ;; at load time.  The flattened standalone replay loads every org
   ;; source file in full, so the bundle is redundant there -- and the
   ;; interpreted source loader needs minutes for its ~2500 forms,
   ;; which reads as a replay hang (measured: >350 s CPU-bound).
   ;; Drop the loader form entirely; the upstream fallback (a warning
   ;; via `message' + `sit-for') is not needed either.
   ((and (consp form)
         (eq (car form) 'condition-case)
         (equal standalone-source-normalize-current-file "org.el")
         (string-match-p "org-loaddefs" (prin1-to-string form)))
    nil)
   ;; Preserve the internal callable surface without replaying GNU's large
   ;; pcase-heavy implementation.  Explicit consumers use the standalone
   ;; public expander through this adapter.
   ((and (consp form)
         (eq (car form) 'defun)
         (equal standalone-source-normalize-current-file "macroexp.el")
         (eq (cadr form) 'macroexp--expand-all))
    (list (standalone-source-normalize--macroexp-expand-all-form)))
   ;; Defining this hook makes the evaluator eagerly expand every subsequent
   ;; load form.  That is unnecessary for interpreted standalone replay and
   ;; makes the accumulated cl-lib boundary heap-layout dependent.
   ((and (consp form)
         (eq (car form) 'defun)
         (equal standalone-source-normalize-current-file "macroexp.el")
         (eq (cadr form) 'internal-macroexpand-for-load))
    nil)
   ((and (consp form)
         (eq (car form) 'defmacro)
         (symbolp (cadr form))
         (equal standalone-source-normalize-current-file "advice.el")
         (eq (cadr form) 'defadvice))
    (list (standalone-source-normalize--advice-defadvice-form)))
   ((and (consp form)
         (eq (car form) 'defun)
         (symbolp (cadr form))
         (eq (cadr form) 'org-set-tag-faces))
    (list (standalone-source-normalize--org-set-tag-faces-form)))
   ((and (consp form)
         (eq (car form) 'defun)
         (symbolp (cadr form))
         (not (standalone-source-normalize--force-retain-defun-p (cadr form)))
         (memq (cadr form)
               standalone-source-normalize-dropped-defun-symbols))
    nil)
   ((and (consp form)
         (eq (car form) 'defsubst)
         (symbolp (cadr form))
         (memq (cadr form)
               standalone-source-normalize-unmarked-elided-defun-symbols))
    (list (list 'fset (list 'quote (cadr form)) ''ignore)))
   ;; The bootstrap `defsubst' / `define-inline' macro stubs are intentionally
   ;; no-op.  Rewrite these definition forms only for files where inline
   ;; helpers are the runtime surface being advanced.
   ((and (consp form)
         (eq (car form) 'defsubst)
         (symbolp (cadr form))
         (listp (caddr form))
         (standalone-source-normalize--inline-callable-file-p))
    (list (standalone-source-normalize--defsubst-form form)))
   ((and (consp form)
         (eq (car form) 'define-inline)
         (symbolp (cadr form))
         (listp (caddr form))
         (standalone-source-normalize--inline-callable-file-p))
    (list (standalone-source-normalize--define-inline-form form)))
   ((and (consp form)
         (eq (car form) 'defun)
         (symbolp (cadr form))
         (let ((group (standalone-source-normalize--bundled-ignore-defun-group
                       (cadr form))))
           (and group (not (eq (cadr form) (car group))))))
    nil)
   ((and (consp form)
         (eq (car form) 'defun)
         (symbolp (cadr form))
         (let ((group (standalone-source-normalize--bundled-ignore-defun-group
                       (cadr form))))
           (and group (eq (cadr form) (car group)))))
    (list
     (standalone-source-normalize--bundled-ignore-defun-form
      (standalone-source-normalize--bundled-ignore-defun-group (cadr form)))))
   ;; Very large function bodies currently exceed the standalone reader's
   ;; cumulative load envelope in vendor replay.  Keep callability metadata
   ;; and a marker, but avoid installing the full body in this diagnostic path.
   ((standalone-source-normalize--large-defun-p form)
    (list (standalone-source-normalize--large-defun-form form)))
   ;; Function docstrings are large in vendor subsystems and do not affect
   ;; runtime callability.  Dropping them avoids cumulative standalone-reader
   ;; pressure while preserving the function's argument list and body.
   ((and (consp form)
         (eq (car form) 'defun)
         (symbolp (cadr form))
         (listp (caddr form))
         (stringp (cadddr form)))
    (list (standalone-source-normalize--defun-form form)))
   ;; `defconst' marks a variable as constant for tooling and sets its value.
   ;; Standalone vendor replay only needs the value binding; using `setq'
   ;; avoids the heavier constant-definition path for large files with many
   ;; regexp/table constants.
   ((and (consp form)
         (eq (car form) 'defconst)
         (symbolp (cadr form))
         (consp (cddr form)))
    (list (list 'progn
                (list 'setq
                      (cadr form)
                      (standalone-source-normalize-form (caddr form)))
                (list 'quote (cadr form)))))
   (t
    (list (standalone-source-normalize-form form)))))

(defun standalone-source-normalize--apply-file-local-shorthands ()
  "Activate the current buffer's file-local `read-symbol-shorthands', if any.

Some vendor packages (notably Magit's own lisp files) rely on Emacs's
read-symbol-shorthands feature: the file's trailing Local Variables
block maps short names such as `and$'/`if-let*' onto this package-
prefixed real symbols (`cond-let--and$'/`cond-let--if-let*'), and the
READER performs that mapping, per buffer.  A plain `read' from a fresh
temp buffer never sees the mapping, so every shorthand call site
normalizes to the bare short symbol -- for names with no global
definition (`and$'/`when$'/`thread$') that is a guaranteed
void-function at runtime, and for names that do exist globally
(`if-let*' etc.) it silently swaps in a different implementation than
the file's author selected.  `hack-local-variables' applies the block
to this (temp) buffer the same way `find-file' would;
`enable-local-eval' stays nil so only variable settings apply, and
errors are ignored so a file with no or malformed local variables
normalizes exactly as before."
  (let ((enable-local-variables :all)
        (enable-local-eval nil)
        (enable-dir-local-variables nil))
    (ignore-errors (hack-local-variables))))

(defun standalone-source-normalize-read-forms-from-file (file)
  "Return top-level forms from FILE, normalized for standalone NeLisp."
  (let ((standalone-source-normalize-current-file
         (file-name-nondirectory file))
        (max-lisp-eval-depth
         (max max-lisp-eval-depth
              standalone-source-normalize-read-max-lisp-eval-depth)))
    (with-temp-buffer
      (insert-file-contents file)
      (standalone-source-normalize--apply-file-local-shorthands)
      (let (forms)
        (if (fboundp 'nelisp--read-all-from-string-native)
            (condition-case err
                (dolist (form
                         (nelisp--read-all-from-string-native
                          (buffer-string)))
                  (setq forms
                        (nconc forms
                               (standalone-source-normalize-top-level-forms
                                form))))
              (error
               (error "cannot read %s: %S" file err)))
          (goto-char (point-min))
          (condition-case err
              (while t
                (setq forms
                      (nconc forms
                             (standalone-source-normalize-top-level-forms
                              (read (current-buffer))))))
            (end-of-file nil)
            (error
             (error "cannot read %s: %S" file err))))
        (nconc forms
               (standalone-source-normalize--synthetic-trailing-forms))))))

(defun standalone-source-normalize--file-state (file)
  "Return the cache-relevant source state for FILE."
  (let ((attrs (file-attributes file)))
    (list :truename (file-truename file)
          :mtime (nth 5 attrs)
          :size (nth 7 attrs)
          ;; Timestamp and size alone let an edit through: two writes in
          ;; the same clock tick that happen to produce the same length
          ;; -- `(defvar a 1)' becoming `(defvar b 2)' -- leave both
          ;; unchanged, and the cache then serves the old forms with no
          ;; sign anything is wrong.  A digest costs one read of a file
          ;; the miss path was about to read anyway.
          :digest (condition-case nil
                      (with-temp-buffer
                        (insert-file-contents-literally file)
                        (secure-hash 'sha1 (current-buffer)))
                    (error nil)))))

(defun standalone-source-normalize--cache-file (file)
  "Return the normalized-source cache path for FILE, or nil."
  (when standalone-source-normalize-cache-directory
    (expand-file-name
     (concat (secure-hash 'sha1 (file-truename file)) ".elcache")
     standalone-source-normalize-cache-directory)))

(defun standalone-source-normalize--cache-read (file)
  "Return cached normalized source strings for FILE, or nil on miss."
  (let ((cache-file (standalone-source-normalize--cache-file file))
        (state (standalone-source-normalize--file-state file)))
    (when (and cache-file (file-readable-p cache-file))
      (condition-case nil
          (with-temp-buffer
            (insert-file-contents cache-file)
            (let ((entry (read (current-buffer))))
              (when (and (consp entry)
                         (= (plist-get entry :version)
                            standalone-source-normalize-cache-version)
                         (equal (plist-get entry :state) state)
                         (listp (plist-get entry :forms)))
                (plist-get entry :forms))))
        (error nil)))))

(defun standalone-source-normalize--cache-write (file forms)
  "Write normalized source FORMS for FILE to the cache when enabled."
  (let ((cache-file (standalone-source-normalize--cache-file file)))
    (when cache-file
      (make-directory (file-name-directory cache-file) t)
      (let ((coding-system-for-write 'utf-8-unix))
        (with-temp-file cache-file
          (let ((print-escape-newlines t))
            (prin1 (list :version standalone-source-normalize-cache-version
                         :state (standalone-source-normalize--file-state file)
                         :forms forms)
                   (current-buffer))))))))

(defun standalone-source-normalize-form-to-string (form)
  "Return normalized FORM as standalone-readable source text."
  (let ((max-lisp-eval-depth
         (max max-lisp-eval-depth
              standalone-source-normalize-read-max-lisp-eval-depth)))
    (let ((print-escape-newlines t)
          ;; `nelisp--eval-source-string' does not yet read the `#'foo'
          ;; abbreviation consistently.  Print `(function foo)' instead.
          (print-quoted nil))
      (prin1-to-string (standalone-source-normalize-form form)))))

(defun standalone-source-normalize-file-to-form-strings (file)
  "Return FILE as a list of normalized top-level source strings."
  (let ((max-lisp-eval-depth
         (max max-lisp-eval-depth
              standalone-source-normalize-read-max-lisp-eval-depth)))
    (or (standalone-source-normalize--cache-read file)
        (let ((forms (mapcar #'standalone-source-normalize-form-to-string
                             (standalone-source-normalize-read-forms-from-file
                              file))))
          (standalone-source-normalize--cache-write file forms)
          forms))))

(defun standalone-source-normalize-file-to-string (file)
  "Return FILE as normalized standalone-readable source text."
  (with-temp-buffer
    (dolist (source (standalone-source-normalize-file-to-form-strings file))
      (insert source)
      (insert "\n"))
    (buffer-string)))

(defun standalone-source-normalize-source-to-progn-string (source)
  "Return SOURCE wrapped as one standalone-readable `progn' form.
The current standalone `nelisp--eval-source-string' development surface
evaluates one top-level form.  Diagnostic tools therefore pass one
explicit `progn' so every source form is evaluated without requiring a
runtime change in nelisp itself."
  (concat "(progn\n" source "\n)"))

(defun standalone-source-normalize-file-to-progn-string (file)
  "Return FILE as normalized source wrapped in one `progn' form."
  (standalone-source-normalize-source-to-progn-string
   (standalone-source-normalize-file-to-string file)))

(provide 'standalone-source-normalize)

;;; standalone-source-normalize.el ends here
