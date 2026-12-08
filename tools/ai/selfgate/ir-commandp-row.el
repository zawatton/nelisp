;;; ir-commandp-row.el --- M-x command predicate workload -*- lexical-binding: t; -*-

;; A fixed sample from the common GNU 31.1 and r96 function names, alternating
;; 1,000 commands and 1,000 noncommands. Keep the load and the byte compilation
;; outside the measured batch. A separately loaded row avoids disturbing the
;; function registration layout of the other self-gate fixtures.
(defconst selfgate-commandp-symbols
  '(
    describe-function car forward-char mapatoms find-file ignore-errors debugger-trap
    window-new-pixel redraw-display get-buffer-process rename-file encode-coding-string
    base64url-encode-region cl-type-of malloc-info memory-info eval-region atan lossage-size
    text-property-any make-local-variable clear-font-cache raise-frame window-width
    make-indirect-buffer profiler-cpu-start write-region set--this-command-keys kill-process
    secure-hash-algorithms iconify-frame find-coding-systems-region-internal open-termscript
    current-thread search-forward-regexp gnutls-available-p re-search-forward window-text-width
    abort-recursive-edit skip-syntax-forward garbage-collect gnutls-error-fatalp delete-process
    ash capitalize-region frame-right-divider-width forward-line file-name-completion
    kill-emacs get-display-property decode-coding-region mapc search-backward-regexp
    file-executable-p search-backward lookup-key scroll-left window-old-body-pixel-width
    upcase-word symbol-with-pos-pos posix-search-backward insert-special-event move-to-column
    memql defining-kbd-macro next-frame replace-region-contents defconst abort-minibuffers
    composition-get-gstring lower-frame process-name upcase-region read-positioning-symbols
    call-last-kbd-macro window-cursor-info set-file-modes standard-category-table
    redirect-debugging-output remove-variable-watcher modify-syntax-entry while
    encode-coding-region set-mouse-pixel-position kill-local-variable lock-buffer
    self-insert-command unhandled-file-name-directory start-kbd-macro network-interface-list
    make-frame-visible window-pixel-width-before-size-change search-forward window-parent
    set-frame-width string= rename-buffer set-buffer-major-mode recenter
    window-lines-pixel-dimensions delete-region eql upcase-initials-region
    minor-mode-key-binding open-dribble-file set-window-margins toggle-frame-tab-bar
    current-local-map find-file-read-only-other-window cond backward-to-indentation nlistp
    clipboard-yank tty-frame-edges auto-fill-mode string-equal indent-tabs-mode
    special-variable-p set-fill-prefix current-input-mode mouse-kill
    sxhash-equal-including-properties delete-window function-equal indent-rigidly-right
    window-text-height make-face-bold-italic load menu-find-file-existing error-slot-value
    isearch-help-for-help x-popup-menu menu-bar--visual-line-mode-enable tty-type
    menu-bar--display-line-numbers-mode-visual tan process-menu-mode interactive
    describe-bindings skip-chars-backward unix-filename-rubout length kill-line
    set-window-fringes next-multiframe-window syntax-table-p define-mode-abbrev symbol-function
    occur-mode-goto-occurrence-other-window font-at prefer-coding-system point-max-marker
    isearch-yank-symbol-or-char signal-names tab-switcher-unmark condition-variable-p
    minibuffer-next-line-completion event-convert-list nonincremental-repeat-search-backward
    keymap--get-keyelt previous-line make-process prog-fill-reindent-defun-default
    sqlite-finalize replace-string declare-equiv-charset register-preview-previous
    expand-file-name isearch-yank-line default-toplevel-value clone-buffer window-vscroll
    Buffer-menu-other-window char-table-range read-abbrev-file close-font delete-directory
    window-resize-apply exit-minibuffer yes-or-no-p forward-list process-tty-name
    kill-this-buffer frame-terminal Buffer-menu-2-window set-process-window-size
    read-char-from-minibuffer-insert-other resize-mini-window-internal tab-bar-duplicate-tab
    marker-insertion-type minibuffer-completion-help prog1 nonincremental-re-search-backward
    sqlite-available-p clone-indirect-buffer multibyte-string-p tab-bar-menu-bar posn-at-x-y
    menu-bar-showhide-fringe-menu-customize-disable string-make-unibyte back-to-indentation
    bidi-find-overridden-directionality mouse-start-secondary frame-live-p
    menu-bar-showhide-fringe-menu-customize documentation-property isearch-yank-kill
    overlays-at tab-bar-switch-to-last-tab string-distance copy-matching-lines
    register-ccl-program Buffer-menu-view set-mouse-position show-paren-local-mode
    visible-frame-list emacs-version string-to-number mouse-drag-top-right-corner
    internal-default-process-sentinel switch-to-prev-buffer window-display-table query-replace
    set-minibuffer-window about-emacs acos electric-newline-and-maybe-indent
    window-combination-limit word-search-forward-lax replace-match buffer-menu-other-window
    integer-or-marker-p tabulated-list-previous-column iso-charset set-right-margin 1-
    elisp-byte-code-mode recent-keys transient-mark-mode user-ptrp describe-prefix-bindings
    current-global-map comment-indent-new-line skip-syntax-backward backward-sentence
    unencodable-char-position key-translate-remove find-composition-internal set-frame-font
    inotify-rm-watch display-buffer force-window-update window-swap-states
    make-condition-variable recover-session-finish font-family-list mouse-kill-secondary
    keymap-prompt write-file group-gid kill-backward-up-list matching-paren
    tab-switcher-delete-backwards long-line-optimizations-p tooltip-mode bidi-resolved-levels
    list-faces-display run-hook-wrapped mouse-set-mark gnutls-bye occur-next window-scroll-bars
    help put-unicode-property-internal find-alternate-file-other-window
    run-window-configuration-change-hook scratch-buffer font-has-char-p
    multi-occur-in-matching-buffers eval font-lock-update next-overlay-change scroll-up-command
    backtrace--locals maximize-window atom first-completion substring-no-properties
    elisp-eval-region-or-buffer time-less-p window-configuration-to-register completing-read
    vc-auto-revert-mode default-file-modes lisp-interaction-mode font-spec list-processes
    current-case-table menu-bar-showhide-tool-bar-menu-customize-enable-left fround
    indent-rigidly-left frame-focus set-selective-display sqlite-commit flush-lines
    command-modes previous-complete-history-element mapcan mouse-yank-secondary
    set-buffer-multibyte menu-bar-showhide-fringe-ind-box insert quit-window thread--blocker
    Buffer-menu-toggle-read-only tty-frame-restack minibuffer-beginning-of-buffer featurep
    raise-sexp coding-system-p center-region abbrev-get end-of-defun min query-replace-regexp
    remove-pos-from-symbol completion-in-region-mode mark-marker universal-argument-more
    backward-prefix-chars set-frame-name string-to-char pop-to-buffer move-point-visually
    kill-ring-save subr-native-lambda-list kill-word use-global-map elisp-byte-compile-buffer
    fmakunbound recover-this-file minibufferp format-find-file discard-input help-quick
    bool-vector fit-frame-to-buffer func-arity read-char-from-minibuffer-insert-char pos-bol
    insert-abbrevs menu-bar-menu-at-x-y eldoc-doc-buffer window-bump-use-time
    mode-line-change-eol process-id tab-select color-supported-p tab-group terpri
    transpose-sexps tty--output-buffer-size Buffer-menu-unmark set-buffer-modified-p
    recenter-current-error point transpose-chars not add-global-abbrev clear-face-cache
    left-char copy-sequence buffer-menu make-bool-vector
    isearch-highlight-lines-matching-regexp logand format-insert-file gap-size forward-sentence
    bool-vector-count-population mouse-drag-region set-buffer insert-file
    tty-suppress-bold-inverse-default-colors view-hello-file frame-scroll-bar-width
    electric-indent-mode subr-name set-justification-left make-string keyboard-escape-quit
    posix-string-match save-buffers-kill-terminal overlay-get cd frame-text-lines
    menu-bar-no-window-divider error-message-string tab-to-tab-stop frame-char-width
    exit-splash-screen text-properties-at mouse-set-secondary set-window-point
    backward-kill-sexp get choose-completion copy-xref-elisp-location toggle-auto-composition
    group-real-gid format-decode-region setcdr size-indication-mode frame-id
    isearch-describe-mode internal--set-buffer-modified-tick toggle-frame-maximized
    window-text-pixel-size format-encode-region display--line-is-continued-p
    abbrev-suggest-show-report frame--face-hash-table revert-buffer-quick window-pixel-top
    enable-theme window-buffer completion-help-at-point frame-position unix-word-rubout
    set-default-toplevel-value isearch-query-replace-regexp window-configuration-frame
    format-write-file face-attribute-relative-p menu-bar-showhide-fringe-menu-customize-reset
    category-set-mnemonics find-file-other-tab substring menu-bar--toggle-truncate-long-lines
    charset-plist indent-relative delete-directory-internal Buffer-menu-mouse-select
    garbage-collect-heapsize mode-line-minor-mode-help message-or-box backward-kill-sentence
    hash-table-rehash-size tab-close-other value< execute-extended-command-cycle
    region-beginning save-buffers-kill-emacs rplacd tab-close buffer-line-statistics
    tab-switcher-prev-line process-list split-root-window-below clear-buffer-auto-save-failure
    move-to-tab-stop window-normal-size set-selection-coding-system char-table-parent
    elisp-index-search frame-text-cols minibuffer-complete-history condition-case
    isearch-del-char defconst-1 split-window-vertically fillarray make-face-unitalic
    frame-parameter isearch-char-by-name defalias previous-column-completion
    internal-show-cursor-p isearch-printing-char locate-file-internal
    tab-bar-switch-to-next-tab sxhash-eq kill-paragraph quit-process Buffer-menu-bury
    char-table-extra-slot downcase-dwim hash-table-count emacs-lisp-native-compile-and-load
    indirect-function tab-bar-rename-tab-by-name byte-to-string mouse-drag-top-edge
    internal-default-process-filter emacs-index-search redraw-frame isearch-tmm-menubar
    processp mark-end-of-sentence frame-window-state-change view-order-manuals maphash
    Buffer-menu-execute current-window-configuration switch-to-buffer insert-before-markers
    transpose-sentences file-attributes universal-coding-system-argument call-interactively
    vc-mode-line module-load menu-bar-showhide-fringe-ind-left read rotate-yank-pointer type-of
    next-line move-overlay previous-buffer set-syntax-table normal-mode
    minibuffer-innermost-command-loop-p list-directory make-network-process minimize-window
    define-coding-system-alias right-char libxml-available-p mouse-tear-off-window overlayp
    column-number-mode buffer-local-variables up-list set-process-sentinel rename-uniquely
    set-charset-plist execute-extended-command window-at make-frame-on-monitor
    window-pixel-width eval-expression set-terminal-coding-system-internal
    mouse-drag-right-edge user-uid isearch-cancel window-height mouse-set-point
    minibuffer-contents forward-sexp overlay-end font-lock-fontify-block
    set-standard-case-table occur-cease-edit put switch-to-minibuffer delete-terminal
    append-next-kill match-data menu-bar-mode window-margins undo-only terminal-name tab-new
    set-char-table-range minibuffer-scroll-up-command thread-buffer-disposition
    describe-no-warranty daemonp set-variable internal-set-alternative-font-family-alist
    Buffer-menu-delete-backwards eobp isearch-occur write-char minibuffer-hide-completions
    gnutls-symmetric-decrypt emacs-lisp-mode-menu upcase-initials
    menu-bar-bottom-and-right-window-divider frame-native-width lock-file-mode
    internal-delete-indirect-variable tab-switch vectorp isearch-yank-word-or-char
    minibuffer-selected-window previous-error-no-select clear-charset-maps mark-defun
    syntax-class-to-char move-beginning-of-line internal--hash-table-index-size
    isearch-toggle-char-fold process-send-string set-justification-full window-live-p
    text-mode-menu charset-priority-list count-matches window-left-child
    toggle-save-desktop-globally make-terminal-frame toggle-uniquify-buffer-names run-hooks
    isearch-end-of-buffer int-to-string end-of-buffer lisp-outline-level lisp-mode-menu
    apply-partially tab-duplicate risky-local-variable-p kill-matching-buffers
    xml-find-file-coding-system menu-bar-bottom-window-divider button-buttonize
    balance-windows-area keymap--merge-bindings indent-rigidly edit-abbrevs-mode
    menu-bar-showhide-tool-bar-menu-customize-enable-bottom
    set-language-environment-input-method set-justification find-buffer-visiting tab-new-to
    set-auto-mode--find-matching-alist-entry display-about-screen tab-bar--define-keys
    auto-save-visited-mode window--pop-up-frames delete-pair cadaar lisp-indent-line seq-uniq
    eval-defun electric--after-char-pos menu-bar-read-lispref elisp--company-deprecated
    tabulated-list-revert redisplay--highlight-overlay-function
    font-lock-after-unfontify-buffer vc-file-clearprops process-menu-delete-process
    decode-coding-inserted-region occur-prev process-kill-buffer-query-function yank-in-context
    syntax-ppss-depth buffer-disable-undo posn-image minibuffer-previous-line-completion
    file-name-non-special center-line-mode custom--frame-color-default
    tab-bar-close-tab-by-name process-file-shell-command end-of-visual-line
    isearch-message-suffix load-theme execute-extended-command--shorter-1
    toggle-enable-multibyte-characters mouse-drag-track cancel-function-timers
    completion-pcm--hilit-commonality electric-quote-mode isearch-complete1
    minibuffer-complete-word help-split-fundoc eval-last-sexp show-paren-function
    electric-quote-local-mode defined-colors tab-switcher-mouse-select window-at-side-list
    fit-window-to-buffer major-mode-restore help-for-help minibuffer-restore-windows
    inverse-add-global-abbrev window--sides-verticalize-frame mouse-kill-ring-save
    ppss-quoted-p--inliner reindent-then-newline-and-indent completing-read-default
    prepend-to-register emacs-lisp-set-electric-text-pairs mouse-set-font copy-face
    switch-to-buffer-other-window next-error-buffer-on-selected-frame auto-raise-mode
    tty-color-gray-shades isearch-yank-char internal--before-with-selected-window
    previous-line-completion seq-empty-p set-face-inverse-video
    xselect-convert-to-text-uri-list iconify-or-deiconify-frame tab-bar--event-to-item
    completion-at-point progress-reporter-do-update window-divider-mode register--jumpable-p
    yank global-visual-line-mode-enable-in-buffer find-library-other-window
    byte-run--anonymize-arg-list toggle-tool-bar-mode-from-frame windows-sharing-edge
    ebrowse-tags-view-definition keymap-global-lookup--anon-cmacro message-bounce obarray-put
    re-builder isearch-search mail arabic-shape-gstring conf-ppd-mode undo-auto--boundaries
    mairix-search oclosure-type 2C-two-columns file-name-quoted-p
    ediff-merge-files-with-ancestor seq-partition tibetan-compose-buffer isearch-fail-pos
    table-heighten-cell timer--low-seconds pp-eval-expression ppss-string-terminator
    c-add-style lisp--el-funcall-position-p describe-char vc--safe-branch-regexps-p
    speedbar-get-focus cl-next-method-p kbd-macro-query oclosure--build-class
    python-fix-imports fill-delete-prefix full-calc-keypad x-color-values todo-archive-mode
    keymap-unset display-local-help cl--generic-method-function binhex-decode-region-internal
    face-differs-from-default-p clear-rectangle display-buffer-pop-up-window sql-solid
    keymap-set-after iso-iso2sgml set-language-info trace-function-background
    sgml-html-meta-auto-coding-function message-mail macroexp-progn pr-ps-buffer-preview
    isearch-process-search-char ido-find-file-read-only eldoc-display-message-no-interference-p
    ebrowse-tags-find-declaration byte-run-strip-symbol-positions use-package-lint
    window-safe-min-pixel-size package-initialize backup-buffer rmail-set-remote-password
    cl--generic-collect-specializers pcomplete-expand-and-complete ppss-min-depth
    viet-encode-viqr-region button-end diff-minor-mode define-fringe-bitmap widget-minor-mode
    log10 ebnf-eps-buffer read-char-choice scroll-all-mode keymap--menu-item-with-binding
    whitespace-report define-prefix-command epa-list-keys completion--hilit-from-re
    url-setup-privacy-info tabulated-list-clear-all-tags browse-url-of-buffer backquote-listify
    python-sort-imports display-screens binhex-decode-region-external
    face-attribute-merged-with whitespace-cleanup-region collapse-delayed-warnings
    standard-display-unicode-special-glyphs frame--size-history antlr-show-makefile-rules
    tty-handle-args htmlfontify-load-rgb-file find-auto-coding message-goto-eoh
    eldoc-minibuffer--cleanup display-fill-column-indicator-mode
    tab-bar-tab-name-format-mouse-face reftex-isearch-minor-mode read-signal-name sql-connect
    momentary-string-display info format-annotate-atomic-property-change rmail-input
    easy-menu-item-present-p iso-german make-obsolete-variable yank-media face-id
    pr-ps-file-ps-print registerv-print-func--inliner ispell-complete-word-interior-frag
    display-delayed-warnings mark-beginning-of-buffer tabulated-list-entry-size->
    iso-cvt-define-menu unrecord-window-buffer byte-compile-file button-type-get
    hi-lock-find-patterns completion--lazy-insert-strings-on-scroll vc-delete-revision
    custom-fix-face-spec emerge-files-with-ancestor format-deannotate-region mpuz butlast
    ido-find-file-read-only-other-frame tty-find-type time-stamp-toggle-active
    cl--slot-descriptor-initform pr-ps-fast-fire tabulated-list-print browse-url-kde
    window-adjust-process-window-size-smallest shadow-define-literal-group
    minibuffer-error-function pr-ps-file-preview event-start follow-scroll-down-window
    completion--try-word-completion multi-isearch-files keymap--menu-item-binding
    add-dir-local-variable file-name-quote simula-mode xselect-uri-list-available-p
    table-split-cell-horizontally cl--class-allparents org-search-view seq-remove master-mode
    line-move vc-pull-and-push help--for-help-make-sections f90-mode vc-kill-buffer-hook
    browse-url-default-android-browser keymap-local-unset--anon-cmacro
    file-cache-minibuffer-complete mouse-drag-frame-move ebnf-syntax-directory
    jka-compr-info-can-append describe-personal-keybindings cl--generic-split-args calc-undo
    derived-mode-add-parents package-recompile-all font-lock-default-function
    which-key-setup-minibuffer basic-save-buffer-1 calendar-hebrew-list-yahrzeits
    custom-handle-keyword window-tool-bar-mode lgstring-glyph-len checkdoc-package-keywords
    macroexp-let* feedmail-run-the-queue cconv--map-diff-elem encode-hz-region rassq-delete-all
    dictionary-tooltip-mode set-face-bold package-report-bug assq-delete-all debug
    frame-configuration-p highlight-changes-remove-highlight blink-matching-check-mismatch
    org-capture-import-remember-templates advice--copy ansi-color-for-comint-mode-on
    substitute-command-keys forward-to-word cl-generic-call-method mh-smail-other-window
    occur-mode-find-occurrence browse-url-with-browser-kind abbrev--suggest-get-totals
    complete-tag use-region-noncontiguous-p sort-columns window--process-window-list
    describe-character-set tab-bar--format-tab faceup-clean-buffer
    isearch--state-success--inliner windmove-display-right context-menu-project
    epa-verify-region file-name-parent-directory ebnf-spool-buffer command-line-1
    ido-display-file tab-bar-format-list java-mode tty-run-terminal-initialization
    c-or-c++-mode cl--generic-load-hist-format antlr-v4-mode menu-bar-update-buffers-1
    list-load-path-shadows oclosure--class-p--inliner package-vc-prepare-patch match-buffers
    describe-current-coding-system window-resizable apropos-variable completion--done
    windmove-swap-states-right isearch--state-word--inliner benchmark set-case-syntax-delims
    checkdoc-eval-current-buffer decoded-time-hour buffer-face-set delete-dups vc-cherry-pick
    mode-line-window-control vc-root-diff minibuffer--message-overlay-pos ediff-files3
    use-region-p japanese-katakana-region occur-engine-line bookmark-delete
    macroexp--trim-backtrace-frame tags-search word-search-regexp vc-update custom-reset-faces
    eudc-insert-record-at-point-into-bbdb vc-rcs-registered project-find-dir
    read-extended-command-1 ido-find-file-other-frame buffer-local-restore-state
    find-tag-regexp cl--struct-class-p--inliner prolog-mode byte-run--set-no-font-lock-keyword
    isearch-toggle-specified-input-method file-remote-p
    ediff-merge-directory-revisions-with-ancestor file-chase-links nslookup
    shell-command-save-pos-or-erase mairix-widget-search tooltip-hide gpm-mouse-mode
    timer--time ediff-buffers eldoc--format-doc-buffer blackbox tty-color-off-gray-diag
    vc-diff-mergebase booleanp global-highlight-changes-mode cl-derived-type-class-docstring
    word-wrap-whitespace-mode define-coding-system makefile-imake-mode jka-compr-installed-p
    project-switch-to-buffer macroexp--warn-wrap customize-themes byte-run--set-debug
    decode-hz-region keymap--check rmail-summary-by-senders custom-autoload describe-widget
    ppss-two-character-syntax bookmark-set-no-overwrite hack-one-local-variable-quotep
    elide-head window--sides-check-failed profiler-find-profile-other-window
    jit-lock--debug-fontify describe-current-display-table seq-each makefile-bsdmake-mode
    seq-some windmove-down uniquify-kill-buffer-function sql-product-interactive
    register-preview-forward-line checkdoc-ispell-interactive messages-buffer strokes-mode
    jit-lock--antiblink-update ispell-region elisp--company-doc-string bash-ts-mode
    looking-back eudc-load-eudc cadar org-submit-bug-report cadr bat-mode face-equal
    outline-minor-mode register-val-insert project-shell user-error image-dired-display-thumbs
    obarray-size cvs-update composition-find-pos-glyph buffer-face-toggle
    mouse-minibuffer-check hi-lock-mode set-language-info-setup-keymap doctex-mode
    cconv--remap-llv vc-dir-root completion--twq-try tags-next-file assoc-default
    project-list-buffers cl--struct-class-docstring--inliner which-key-show-minor-mode-keymap
    add-submenu 2C-command kbd org-capture timer--time-setter insert-kbd-macro
    fill-french-nobreak-p ediff-merge-directories help--filter-info-list vc-rename-file
    jit-lock-refontify enable-flow-control oclosure--accessor-docstring sieve-mode
    custom-theme-enabled-p pr-txt-region custom-check-theme rectangle-mark-mode
    next-error-message-highlight reftex-citation display-mm-width python-remove-import
    shell-command-sentinel c++-ts-mode make-composed-keymap edebug-all-defs turn-on-font-lock
    dictionary advice--tweak bs-cycle-next insert-tab iso-tex2iso electric-indent-save-hook
    calc-grab-sum-down conf-mode-maybe Info-on-current-buffer elisp--xref-find-definitions
    kkc-region syntax-ppss-flush-cache image-dired-dired-edit-comment-and-tags
    tooltip-show-help compilation-shell-minor-mode face-doc-string bookmark-bmenu-search
    built-in-class--index-table japanese-hiragana-region substitute-env-vars
    project-find-matching-buffer hack-read-symbol-shorthands
    ido-find-alternate-file-other-window help-key-description lgrep help--shadow-lookup
    table-insert-row-column comment-normalize-vars project-find-regexp
    delete-auto-save-file-if-necessary global-whitespace-mode button--area-button-p
    apropos-local-value custom-available-themes add-file-local-variable abbrev--describe
    allout-widgets-mode timerp mouse-drag-throw isearch--state-other-end eudc-get-email
    posn-col-row vc-print-root-log completion--styles so-long-minor-mode
    mouse-generate-font-menu toggle-rot13-mode vc-version-backup-file-name
    rmail-next-labeled-message cl-slot-descriptor-p--inliner ps-spool-buffer run-mode-hooks
    sort-pages register--get-method-type compilation-minor-mode lgstring-remove-glyph
    ununderline-region window--even-window-sizes uudecode-decode-region-internal
    menu-bar-menu-frame-live-and-visible-p find-library make-xref-elisp-location--cmacro
    dbus-handle-event cl--generic-generalizer-priority strokes-compose-complex-stroke
    xselect-convert-to-delete org-toggle-sticky-agenda syntax-propertize-via-font-lock
    which-key-show-keymap fill-delete-newlines emoji-describe tab-switcher-delete-from-list
    ifconfig display-buffer--special-action diary display-buffer-in-atom-window mh-nmail
    registerv-jump-func--inliner vc-log-mergebase tty-color-clear info-complete-symbol
    window--combination-resizable emerge-revisions make-initial-minibuffer-frame
    fido-vertical-mode mouse-movement-p rmail-kill-label load-history-filename-element ftp
    make-mode-line-mouse-map table-recognize-cell jit-lock-context-fontify studlify-word
    font-lock-default-fontify-syntactically vc-region-history window--subtree goto-address-mode
    show-paren--locate-near-paren epa-import-armor-in-region gui--selection-value-internal
    sql-interbase completion-pcm--filename-try-filter vc-revert calculate-lisp-indent find-tag
    occur--targets-start sieve-upload text-clone--maintain info-lookup-reset
    keymap-local-lookup windmove-delete-up help--refresh-lossage-buffer subword-mode
    mouse-fixup-help-message vera-mode display-grayscale-p list-multisession-values
    isearch-process-search-string smtpmail-send-queued-mail format-annotate-region
    image-dired-minor-mode window-child xref-go-back end-of-paragraph-text shr-render-region
    display-color-cells find-tag-other-window temp-buffer-window-setup bibtex-initialize
    fill-individual-paragraphs-citation epa-mail-sign fill-comment-paragraph browse-url-elinks
    window-max-chars-per-line pr-printify-region make-frame-names-alist
    highlight-changes-next-change cl-struct-p find-grep-dired put-charset-property snmp-mode
    posn-point Helper-help tooltip-show-help-non-mode global-display-line-numbers-mode
    walk-window-tree-1 server-mode accessor--type delimit-columns-region
    completion--cache-all-sorted-completions grep-find cl-generic-make-generalizer
    which-key-show-top-level default-font-height vc-delete-file font-lock-unfontify-region
    find-function minibuffer--regexp-after-change info-xref-check-all-custom color-values
    zrgrep uniquify--buffer-refresh pcomplete-expand next-error-quit-window asm-mode
    custom-theme--load-path mh-send-letter oclosure-interactive-form customize-mode
    search-backward-lax-whitespace duplicate-line bindings--menu-item-string help-mode
    keep-lines-read-args sort-lines completion-pcm-all-completions eww-browse
    region-noncontiguous-p diary-icalendar-import-buffer xor gdb-script-mode
    window-point-context-use list-fontsets make-backup-file-name ebnf-print-region
    isearch--state-success image-dired-display-thumbs-append
    window-point-context-use-default-function windmove-display-down seq-copy
    pr-toggle-ghostscript eldoc--message-command-p vc-push help-make-usage repeat
    indent-to-left-margin list-input-methods uniquify-rename-buffer traceroute
    window-resizable-p ebrowse-tags-view-definition-other-frame symbol-file
    epa-dired-do-decrypt take-while ediff-toggle-multiframe font-menu-add-default
    vc-prepare-patch elisp-eldoc-documentation-function
    copy-dir-locals-to-file-locals-prop-line ppss-open-parens--inliner global-subword-mode
    oclosure-accessor--type js-json-mode window-safe-min-size package-vc-install
    cl--struct-get-class latex-mode show-paren--categorize-paren table-justify-column
    internal-macroexpand-for-load find-variable face-attribute bs-customize cconv-fv
    goto-address-at-point jit-lock-stealth-fontify describe-variable find-multibyte-characters
    message-news-other-window built-in-class--docstring feedmail-run-the-queue-global-prompt
    eldoc-documentation-compose-eagerly fortune text-mode-context-menu c-guess-region
    tab-bar-get-buffer-tab find-library-other-frame backup-extract-version recompile
    cl-generic-apply org-agenda-to-appt redisplay--unhighlight-overlay-function
    pp-eval-last-sexp eldoc-display-in-echo-area rmail-previous-labeled-message cddaar
    table-capture elisp-flymake-checkdoc tags-loop-continue window--check checkdoc-defun
    mouse-drag-frame-resize customize-toggle-option font-lock-after-change-function ffap-next
    remove-yank-excluded-properties eudc-set-server map-keymap-sorted report-emacs-bug
    window--try-to-split-window-in-direction print-region rmc--add-key-description
    follow-delete-other-windows-and-split display-multi-font-p
    type-break-guesstimate-keystroke-threshold string-trim-left allout-outlinify-sticky
    cvs-dired-noselect kill-ring-deindent-mode window-at-side-p replace-regexp-as-diff
    lisp-string-in-doc-position-p system-taskbar-mode eldoc-display-message-p emoji-search
    set-mouse-absolute-pixel-position calc-embedded-activate substitute-key-definition
    windmove-delete-default-keybindings lisp-indent-function file-cache-add-directory-list
    cl-generic-generalizers browse-url-default-gtk-browser lgstring-glyph-boundary rcirc
    startup-redirect-eln-cache pr-ps-mode-print make-face-x-resource-internal
    pixel-scroll-precision-mode frame-initialize table-unrecognize-table seq-drop-while
    cl-font-lock-built-in-mode faces--string-with-color iso-cvt-write-only
    custom-add-package-version epa-dired-do-sign advice--buffer-local info-xref-check
    window--try-vertical-split package-vc-install-selected-packages error-type-p
    strokes-list-strokes major-mode-remap eudc-get-phone secondary-selection-from-region
    ido-write-file locate-dominating-file ethio-replace-space read-number lpr-buffer seq-rest
    rmail-summary-by-thread window--state-get-1 Info-mode registerv-print-func bubbles
    fill-context-prefix global-goto-address-mode advice-function-mapc display-line-numbers-mode
    with-no-warnings find-tag-noselect string> rmail-summary-by-topic lsh profiler-find-profile
    context-menu-middle-separator display-time-mode face-spec-set-match-display
    windmove-display-up split-window-sensibly pr-ps-file-print char-from-name ediff-customize
    get-locale-names package-upgrade-all emacs-index--prompt calc encoded-string-description
    eww-open-file font-lock-choose-keywords mh-version mark-thing-at-mouse
    rectangle-number-lines undo-auto--undoable-change pr-txt-directory
    define-translation-hash-table epa-import-keys-region elisp-outline-search
    hi-lock-line-face-buffer frame-id-live-p clean-buffer-list isearch--state-barrier--inliner
    ispell-kill-ispell tab-bar--undefine-keys hanoi-unix window-default-line-height
    vc-root-log-incoming backquote-list*-function bibtex-search-entry caaadr
    emoji-zoom-increase display-buffer-in-child-frame message-recover keyboard-translate
    rmail-sort-by-labels values--store-value bookmark-write parse-colon-path cvs-examine
    menu-bar-frame-for-menubar message-resend window-absolute-body-pixel-edges conf-colon-mode
    help--for-help-make-commands hi-lock-face-buffer custom-add-choice strokes-help
    macroexp-unprogn python-ts-mode font-lock-extend-region-wholelines ps-nb-pages-region
    hack-local-variables-filter ebnf-syntax-buffer help-form-show encode-hz-buffer
    show-paren--delete-context-overlay eshell completion--insert-vertical pr-toggle-header
    backup-buffer-copy untabify cconv-analyze-form align-entire cl--generic-search-method
    vc-revert-or-delete-revision text-mode--get-fullwidth-table remember
    hack-dir-local--get-variables nato-region xref-elisp-location-p--inliner touch-screen-hold
    substitute-key-definition-key highlight-compare-with-file
    minibuffer-default-add-shell-commands ibuffer mouse-set-mark-fast dictionary-mode plusp
    customize-save-customized oclosure--p ebnf-spool-file mouse-menu-non-singleton
    cfengine2-mode tabulated-list--available-space sql-sybase display-buffer-same-window
    elixir-ts-mode turn-off-auto-fill url-handler-mode register--insertable-p emoji-zoom-reset
    advice--set-buffer-local table-span-cell Buffer-menu--unmark eshell-mode
    face-attribute-specified-or ebrowse-tags-find-definition-other-frame pcomplete/luatex
    snmpv2-mode xref-show-xrefs browse-url electric-helpify align-current
    url-parse-query-string diff-buffers build-mail-abbrevs windmove-display-same-window
    rx-let-eval ps-spool-region-with-faces timeout-debounce cpp-parse-edit path-separator
    quail-update-leim-list-file vc-error-occurred sql-ms make-ring dns-lookup-host
    comment-with-narrowing global-hi-lock-mode check-ccl-program eudc-try-bbdb-insert
    epg-make-context vc-annotate insert-image eieio-browse find-change-log org-version
    org-load-modules-maybe whitespace-cleanup pcomplete/expand file-notify-handle-event
    ethio-java-to-fidel-buffer delete-whitespace-rectangle octave-maybe-mode org-cycle-global
    gravatar-retrieve-synchronously repeat-exit define-ibuffer-op c-macro-expand
    newsticker-running-p eww executable-command-find-posix-p disable-command turn-on-reftex
    css-lookup-symbol ert-font-lock-test-file c-ts-mode turn-off-flyspell
    file-cache-add-directory-using-find use-package-handler/:bind-keymap
    align-newline-and-indent use-package-handler/:bind project-display-buffer-other-frame
    ansi-color-process-output image-dired-jump-thumbnail-buffer eval-when-compile
    describe-keymap pcomplete/seq mouse-drag-drag titdic-convert hi-lock-face-phrase-buffer
    defmacro customize-option-other-window pcomplete/cvs kmacro-end-and-call-macro
    ffap-url-at-point kmacro-keymap cond* vc-print-log native-compile-async
    ispell-comments-and-strings widget-setup cmake-ts-mode custom-buffer-create rmail-mime
    url-file window-layout-flip-topdown lao-transcribe-roman-to-lao-string newsticker-show-news
    ert-font-lock-deftest-file mail-mode prog2 conf-space-mode pcomplete/tlmgr todo-mode
    eudc-capf-message-expand-name gud-gdb send-to--resolve-handler
    ebrowse-tags-view-declaration insert-image-file vc-register newsticker-ticker-running-p
    dabbrev-expand save-window-excursion js-base-mode pcomplete/test
    dictionary-mouse-popup-matching-words standard-display-ascii
    mairix-widget-search-based-on-article define-advice rmail describe-display-table
    lpr-customize shell-bookmark-jump xref-find-definitions-other-frame oclosure-define
    quoted-printable-decode-region rot13-string calc-grab-rectangle pcomplete/fmt finger
    dictionary-context-menu time-stamp color-name-to-rgb delete-selection-local-mode
    multi-isearch-switch-buffer org-agenda-list-stuck-projects defgroup emerge-buffers
    diff-no-select table-insert ctl-x-5-prefix epa-encrypt-region pcomplete/bcc32
    text-scale-increase pop3-movemail typescript-ts-base-mode org-babel-do-load-languages
    metafont-mode coding-system-translation-table-for-encode compilation-next-error-function
    pcomplete/dnf remember-other-frame url-queue-retrieve epa-search-keys vc-dir-bookmark-jump
    pr-toggle-file-tumble org-run-like-in-org-mode tags-query-replace tool-bar-local-item
    vc-edit-next-command checkdoc-batch which-key-show-full-keymap
    setup-ethiopic-environment-internal pr-despool-ps-print pcomplete/unexpand vc-ediff
    timeout-debounced-func bookmark-rename ansi-color-compilation-filter customize-option
    string-edit browse-url-xdg-open isearch-process-search-multibyte-characters
    epa-file-disable nslookup-host-ipv6 ebrowse-tags-find-definition when table-recognize
    skeleton-insert zap-up-to-char package-installed-p list-colors-display pcomplete/chroot
    package-autosuggest-mode oclosure--lambda tcl-mode tsx-ts-mode-maybe
    checkdoc-ispell-message-interactive delete-extract-rectangle ebnf-insert-style dotimes
    windmove-display-new-frame auth-source-pass-enable help-at-pt-cancel-timer custom-set-icons
    tex-mode mail-completion-at-point-function image-crop with-temp-buffer-window
    project-compile seq-doseq highlight-changes-visible-mode easy-mmode-define-minor-mode
    ange-ftp-reread-dir rmail-movemail-variant-p emerge-files if-let*
    ebrowse-tags-loop-continue defmath cancel-debug-on-entry url-retrieve
    editorconfig-conf-mode minibuffer-with-setup-hook table-justify-cell ido-read-buffer
    strokes-decode-buffer save-match-data elp-instrument-package truncate-string-pixelwise
    rmail-add-label easy-mmode-define-global-mode info-emacs-bug frameset-save bs-show
    go-mod-ts-mode-maybe sql-mode lao-transcribe-single-roman-syllable-to-lao
    find-function-on-key-other-frame define-minor-mode holidays ESC-prefix
    xref-find-definitions-other-window custom-menu-create wallpaper-set gmm-error
    toggle-viper-mode pcomplete/tail pcomplete-list put-image timeclock-workday-elapsed-string
    customize-object lua-mode send-to-supported-p find-dired server-save-buffers-kill-terminal
    tildify-mode turn-off-hideshow mh-smail tool-bar-local-item-from-menu vc-pull perl-flymake
    ido-display-buffer setup-european-environment-map man pcomplete/numfmt describe-command
    unbind-key cursor-intangible-mode transient-remove-suffix describe-coding-system
    def-edebug-spec serial-term url-build-query-string table-query-dimension pcomplete/runcon
    customize-icon with-delayed-message vc-merge url-cid vc-apply-root-to-other-working-tree
    transient-replace-suffix table-insert-column latexenc-coding-system-to-inputenc
    iso-iso2duden jka-compr-handler newsticker-treeview mail-quote-printable ibuffer-jump
    pcomplete/rm project-or-external-find-regexp tibetan-char-p dired-jump-other-window
    reftex-reset-scanning-information image-dired-dired-toggle-marked-thumbs
    truncate-string-to-width html-mode archive-mode ediff-documentation
    find-function-setup-keys talk-connect widget-value pr-ps-utility enriched-decode
    Info-tagify make-comint-in-buffer ispell-message mh-smail-batch mhtml-mode
    tabulated-list-get-id executable-set-magic cl--generic-dispatches--inliner message-news
    clear-visited-file-modtime bookmark-bmenu-list timeclock-query-out japanese-hankaku-region
    get-language-info perl-mode standard-display-8bit browse-url-mail occur-revert-function
    windmove-display-new-tab tabulated-list--get-sorter file-cache-add-file
    completions--after-change multi-isearch-buffers-regexp widget-insert
    find-function-other-window elisp-scope-analyze-form m4-mode directory-abbrev-make-regexp
    browse-url-generic format-seconds eshell-command cl--make-slot-descriptor
    project-shell-command multiple-command-partition-arguments speedbar-window-mode
    advice--make-docstring speedbar tabulated-list-print-fake-header copy-rectangle-as-kill
    ert-run-tests-batch-and-exit mairix-update-database oclosure--fix-type dired-from-menubar
    read-all-face-attributes org-store-agenda-views undelete-frame--save-deleted-frame
    ido-find-file-in-dir lgstring-set-glyph pp-buffer tty-color-24bit browse-url-mozilla
    fill-individual-paragraphs-prefix table-split-cell face-all-attributes
    delimit-columns-customize tabulated-list-make-glyphless-char-display-table
    completion-preview-mode cconv-convert vc-root-version-diff startup--debug
    ediff-patch-buffer compose-glyph-string-relative emerge-merge-directories
    major-mode-suspend checkdoc-ispell-current-buffer format-prompt cwarn-mode
    compose-gstring-for-dotted-circle cpp-highlight-buffer color-defined-p package-vc-rebuild
    lisp-indent-calc-next project-switch-project caaar thread-handle-event
    cl--generic-edebug-make-name elp-instrument-function tab-bar--tab-bar-lines-for-frame
    ebnf-syntax-region set-default-coding-systems image-dired-mark-tagged-files
    save-mark-and-excursion--restore decipher backtrace highlight-compare-buffers
    insert-for-yank lao-compose-region define-mail-user-agent
    find-lisp-find-dired-subdirectories get-upcase-table message-forward flyspell--mode-off
    rgrep window-divider-width-valid-p calendar advice-mapc image-minor-mode
    selected-window-group vc-next-action face-read-string epa-mail-import-keys
    completion--complete-and-exit package-autoremove next-error-internal
    project-query-replace-regexp isearch-backslash header-line-indent-mode
    describe-european-environment-map pr-toggle-tumble seq-union
    package-vc-install-from-checkout mail-hist-put-headers-into-history find-tag-other-frame
    view-help-file tibetan-decompose-buffer byte-compile-warn-obsolete vc-root-diff-outgoing
    scan-buf-move-to-region faceup-render-view-buffer subst-char-in-string
    pr-toggle-file-landscape erc-handle-irc-url which-key-show-previous-page-cycle
    elisp-flymake--byte-compile-done help-with-tutorial 1value snake vc-state
    windmove-display-default-keybindings elisp--xref-filter-definitions epa-verify-file
    pcomplete/head zone pixel-scroll-precision-scroll-up-page windmove-swap-states-up
    auth-source-pass-get bibtex-mode timer--args tsx-ts-mode mode-line-modified-help-echo
    elp-instrument-list ppss-open-parens pr-show-ps-setup pp-display-expression verilog-mode
    canonicalize-coding-system-name edt-set-scroll-margins next-error-buffer-p
    ispell-complete-word antlr-set-tabs org-koma-letter-export-to-pdf seq-reduce
    strokes-load-user-strokes face-remap-set-base eshell-execute-file display-popup-menus-p
    kmacro-name-last-macro window-absolute-pixel-edges View-exit-and-edit
    cl--generic-make-method--cmacro org-reload window--make-major-side-window
    vc-root-diff-incoming event-apply-shift-modifier electric-pair-mode
    Buffer-menu--selection-message ebrowse-save-tree-as undo--wrap-and-run-primitive-undo
    epa-dired-do-encrypt called-interactively-p ielm pcomplete/split
    project-execute-extended-command tab-bar-format-tabs js-jsx-mode elisp--eval-last-sexp
    package-autosuggest fileloop-initialize-search customize-saved cl-defmethod
    pr-toggle-file-duplex make-char-internal help-find-source use-package-handler/:delight
    vc-print-change-log vc-make-version-backup rot13-region window-with-parameter
    ebnf-eps-region xselect-convert-to-save-targets customize-rogue customize-mark-as-set
    flyspell-region declare-function hexlify-buffer seq-reverse timeclock-status-string
    auto-fill-function customize-unsaved abbrev--symbol delete-rectangle
    cl--slot-descriptor-props--inliner hs-indentation-mode frame-list-z-order
    find-function-on-key regexp-opt project-root-find-file decoded-time-hour--inliner
    vc-print-root-change-log Man-bookmark-jump epa-list-secret-keys with-silent-modifications
    use-package-jump-to-package-form window-deletable-p))

(defun selfgate-cmdp (n)
  "Enumerate commands over 2,000 fixed symbols N times."
  (let ((step (byte-compile
               '(lambda (symbols)
                  (let ((count 0))
                    (dolist (symbol symbols count)
                      (when (commandp symbol)
                        (setq count (1+ count)))))))))
    (dotimes (_ n)
      (setq selfgate-sink (funcall step selfgate-commandp-symbols)))
    (when (> n 0)
      (unless (= selfgate-sink 1000)
        (error "Unexpected command count: %S" selfgate-sink)))))
