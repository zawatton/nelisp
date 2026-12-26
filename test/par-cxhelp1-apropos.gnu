COMMANDS
Type RET on an entry to view its full documentation.

cxhelp1-apropos-command	      M-x ... RET
  Apropos parity command.

POINT=1
VARIABLES
Type RET on a type label to view its full documentation.

cxhelp1-apropos-variable
  Variable: Apropos parity variable.
  Value: 2

POINT=1
APROPOS
Type RET on a type label to view its full documentation.

cxhelp1-apropos-command
  Command: Apropos parity command.
cxhelp1-apropos-variable
  Variable: Apropos parity variable.
  Value: 2
  Properties: variable-documentation

POINT=1
DOCUMENTATION
Type RET on a type label to view its full documentation.

cxhelp1-apropos-command
  Command: Apropos parity command.
cxhelp1-apropos-variable
  Variable: Apropos parity variable.
  Value: 2
  Properties: variable-documentation

POINT=1
LIBRARY
Type RET on a type label to view its full documentation.

Library ‘apropos’ provides: apropos
and requires: <nothing>

apropos
  Command: Show all meaningful Lisp symbols whose names match PATTERN.
  Group: Apropos commands for users and programmers.
  Properties: group-documentation custom-prefix custom-group function-history
apropos--current
  Variable: List of current Apropos function followed by its arguments.
  Value: (apropos-command "^cxhelp1-apropos-command$" nil nil)
  Properties: variable-documentation
apropos--documentation-add
  Function: (not documented)
apropos--documentation-add-from-elc
  Function: (not documented)
apropos--map-preloaded-atoms
  Function: Like ‘mapatoms’ but only enumerates functions&vars that are
            predefined.
apropos--preamble
  Function: (not documented)
apropos--revert-buffer
  Function: Regenerate current Apropos buffer using ‘apropos--current’.
apropos--set-window
  Function: Associate the ‘*Apropos*’ buffer with its selected window.
apropos--window
  Variable: Last window the ‘*Apropos*’ buffer was displayed in.
  Value: nil
  Properties: variable-documentation
apropos-accumulator
  Variable: Alist of symbols already found in current apropos run.
  Value: ((apropos 678 "Show all meaningful Lisp symbols whose names…
  Properties: variable-documentation
apropos-all-words
  Variable: Current list of words and synonyms.
  Value: nil
  Properties: variable-documentation
apropos-all-words-regexp
  Variable: Regexp matching ‘apropos-all-words’.
  Value: "Apropos parity command"
  Properties: variable-documentation
apropos-button
  Face: Face for buttons that indicate a face in Apropos.
  Properties: face-defface-spec face-modified face face-documentation
              custom-version
apropos-calc-scores
  Function: Return apropos scores for string STR matching WORDS.
apropos-command
  Command: Show commands (interactively callable functions) that match
           PATTERN.
  Properties: button-category-symbol function-history
apropos-compact-layout
  User option: If non-nil, use a single line per binding.
  Value: nil
  Properties: standard-value custom-type variable-documentation
              custom-requests
apropos-describe-plist
  Function: Display a pretty listing of SYMBOL’s plist.
apropos-do-all
  User option: Non-nil means apropos commands will search more extensively.
  Value: nil
  Properties: standard-value custom-type variable-documentation
              custom-requests
apropos-documentation
  Command: Show symbols whose documentation contains matches for PATTERN.
  Properties: function-history
apropos-documentation-check-doc-file
  Function: (not documented)
apropos-documentation-internal
  Function: (not documented)
apropos-documentation-property
  Function: Like (documentation-property SYMBOL PROPERTY RAW) but handle
            errors.
  Properties: function-history
apropos-documentation-sort-by-scores
  User option: Non-nil means sort matches by scores; best match is shown
               first.
  Value: t
  Properties: standard-value custom-type variable-documentation
              custom-requests
apropos-false-hit-str
  Function: Return t if STR is not really matched by the current keywords.
apropos-false-hit-symbol
  Function: Return t if SYMBOL is not really matched by the current keywords.
apropos-files-scanned
  Variable: List of elc files already scanned in current run of
            ‘apropos-documentation’.
  Value: nil
  Properties: variable-documentation
apropos-follow
  Command: Invokes any button at point, otherwise invokes the nearest label
           button.
  Properties: event-symbol-element-mask event-symbol-elements modifier-cache
apropos-format-plist
  Function: Return a string representation of the plist PL.
apropos-function
  Command: Show functions that match PATTERN.
  Properties: button-category-symbol function-history
apropos-function-button
  Face: Button face indicating a function, macro, or command in Apropos.
  Properties: face-defface-spec face-modified face face-documentation
              custom-version
apropos-keybinding
  Face: Face for lists of keybinding in Apropos output.
  Properties: face-defface-spec face-modified face face-documentation
              custom-version
apropos-library
  Command: List the variables and functions defined by library FILE.
  Properties: button-category-symbol function-history
apropos-library-button
  Function: (not documented)
apropos-local-value
  Command: Show buffer-local variables whose values match PATTERN.
  Properties: function-history
apropos-local-variable
  Command: Show buffer-local variables that match PATTERN.
  Properties: function-history
apropos-match-face
  User option: Face for matching text in Apropos documentation/value, or nil
               for none.
  Value: match
  Properties: standard-value custom-type custom-version
              variable-documentation custom-requests
apropos-misc-button
  Face: Button face indicating a miscellaneous object type in Apropos.
  Properties: face-defface-spec face-modified face face-documentation
              custom-version
apropos-mode
  Command: Major mode for following hyperlinks in output of apropos commands.
  Properties: derived-mode-parent derived-mode--all-parents mode-class
apropos-mode-abbrev-table
  Variable: Abbrev table for ‘apropos-mode’.
  Value: #<obarray n=1>
  Properties: definition-name variable-documentation
apropos-mode-abbrev-table
  Variable: Abbrev table for ‘apropos-mode’.
  Value: #<obarray n=1>
  Properties: definition-name variable-documentation
apropos-mode-hook
  Variable: Hook run when mode is turned on.
  Value: nil
  Properties: variable-documentation
apropos-mode-hook
  Variable: Hook run when mode is turned on.
  Value: nil
  Properties: variable-documentation
apropos-mode-map
  Variable: Keymap used in Apropos mode.
  Value: (keymap (112 . apropos-previous-symbol) (110 . apropos-next…
  Properties: variable-documentation
apropos-mode-map
  Variable: Keymap used in Apropos mode.
  Value: (keymap (112 . apropos-previous-symbol) (110 . apropos-next…
  Properties: variable-documentation
apropos-mode-syntax-table
  Variable: Syntax table for ‘apropos-mode’.
  Value: #^[nil #^[nil #^[(0) nil syntax-table #^^[3 0 (1) (1) (1) (…
  Properties: definition-name variable-documentation
apropos-multi-type
  Variable: If non-nil, this apropos query concerns multiple types.
  Value: t
  Properties: variable-documentation
apropos-next-label-button
  Function: Return the next apropos label button after POS, or nil if there’s
            none.
apropos-next-symbol
  Command: Move cursor down to the next symbol in an ‘apropos-mode’ buffer.
apropos-parse-pattern
  Function: Rewrite a list of words to a regexp matching all permutations.
apropos-pattern
  Variable: Apropos pattern as entered by user.
  Value: ""
  Properties: variable-documentation
apropos-pattern-quoted
  Variable: Apropos pattern passed through ‘regexp-quote’.
  Value: "Apropos parity command"
  Properties: variable-documentation
apropos-previous-symbol
  Command: Move cursor back to the last symbol in an ‘apropos-mode’ buffer.
apropos-print
  Function: Output result of apropos searching into buffer ‘*Apropos*’.
apropos-print-doc
  Function: (not documented)
apropos-property
  Face: Face for property name in Apropos output, or nil for none.
  Properties: face-defface-spec face-modified face face-documentation
              custom-version
apropos-read-pattern
  Function: Read an apropos pattern, either a word list or a regexp.
  Properties: function-history
apropos-regexp
  Variable: Regexp used in current apropos run.
  Value: "Apropos parity command"
  Properties: variable-documentation
apropos-safe-documentation
  Function: Like ‘documentation’, except it avoids calling ‘get_doc_string’.
apropos-score-doc
  Function: Return apropos score for documentation string DOC.
apropos-score-str
  Function: Return apropos score for string STR.
apropos-score-symbol
  Function: Return apropos score for SYMBOL.
apropos-sort-by-scores
  User option: Non-nil means sort matches by scores; best match is shown
               first.
  Value: nil
  Properties: standard-value custom-type variable-documentation
              custom-requests
apropos-symbol
  Face: Face for the symbol name in Apropos output.
  Properties: face-defface-spec face-modified face face-documentation
              custom-version button-category-symbol
apropos-symbol-button-display-help
  Function: Display further help for the ‘apropos-symbol’ button BUTTON.
apropos-symbols-internal
  Function: (not documented)
apropos-synonyms
  Variable: List of synonyms known by apropos.
  Value: (("find" "open" "edit") ("kill" "cut") ("yank" "paste") ("r…
  Properties: variable-documentation
apropos-true-hit
  Function: Return t if STR is a genuine hit.
apropos-true-hit-doc
  Function: Return t if DOC is really matched by the current keywords.
apropos-user-option
  Command: Show user options that match PATTERN.
  Properties: button-category-symbol function-history
apropos-user-option-button
  Face: Button face indicating a user option in Apropos.
  Properties: face-defface-spec face-modified face face-documentation
              custom-version
apropos-value
  Command: Show all symbols whose value’s printed representation matches
           PATTERN.
  Properties: function-history
apropos-value-internal
  Function: (not documented)
apropos-variable
  Command: Show variables that match PATTERN.
  Properties: button-category-symbol function-history
apropos-variable-button
  Face: Button face indicating a variable in Apropos.
  Properties: face-defface-spec face-modified face face-documentation
              custom-version
apropos-words
  Variable: Current list of apropos words extracted from ‘apropos-pattern’.
  Value: nil
  Properties: variable-documentation
apropos-words-to-regexp
  Function: Return a regexp matching any two of the words in WORDS.
command-apropos
  Command: Show commands (interactively callable functions) that match
           PATTERN.
  Properties: function-history

POINT=1
