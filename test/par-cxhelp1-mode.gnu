Major mode fundamental-mode

The major mode is  mode defined in simple.el:

Major mode not specialized for anything in particular.
Other major modes are defined by comparison with this one.

Global minor mode auto-compression-mode

Auto-Compression minor mode (no indicator):
Toggle Auto Compression mode.

Auto Compression mode is a global minor mode.  When enabled,
compressed files are automatically uncompressed for reading, and
compressed when writing.

This is a global minor mode.  If called interactively, toggle the
‘Auto-Compression mode’ mode.  If the prefix argument is positive,
enable the mode, and if it is zero or negative, disable the mode.

If called from Lisp, toggle the mode if ARG is ‘toggle’.  Enable the
mode if ARG is nil, omitted, or is a positive number.  Disable the mode
if ARG is a negative number.

To check whether the minor mode is enabled in the current buffer,
evaluate ‘(default-value 'auto-compression-mode)’.

The mode’s hook is called both when the mode is enabled and when it is
disabled.

Global minor mode auto-encryption-mode

Auto-Encryption minor mode (no indicator):
Toggle automatic file encryption/decryption (Auto Encryption mode).

This is a global minor mode.  If called interactively, toggle the
‘Auto-Encryption mode’ mode.  If the prefix argument is positive, enable
the mode, and if it is zero or negative, disable the mode.

If called from Lisp, toggle the mode if ARG is ‘toggle’.  Enable the
mode if ARG is nil, omitted, or is a positive number.  Disable the mode
if ARG is a negative number.

To check whether the minor mode is enabled in the current buffer,
evaluate ‘(default-value 'auto-encryption-mode)’.

The mode’s hook is called both when the mode is enabled and when it is
disabled.

Global minor mode electric-indent-mode

Electric-Indent minor mode (no indicator):
Toggle on-the-fly reindentation of text lines (Electric Indent mode).

When enabled, this reindents whenever the hook ‘electric-indent-functions’
returns non-nil, or if you insert one of the "electric characters".
The electric characters normally include the newline, but can
also include other characters as needed by the major mode; see
‘electric-indent-chars’ for the actual list.

By "reindent" we mean remove any existing indentation, and then
indent the line according to context and rules of the major mode.

This is a global minor mode.  To toggle the mode in a single buffer,
use ‘electric-indent-local-mode’.

This is a global minor mode.  If called interactively, toggle the
‘Electric-Indent mode’ mode.  If the prefix argument is positive, enable
the mode, and if it is zero or negative, disable the mode.

If called from Lisp, toggle the mode if ARG is ‘toggle’.  Enable the
mode if ARG is nil, omitted, or is a positive number.  Disable the mode
if ARG is a negative number.

To check whether the minor mode is enabled in the current buffer,
evaluate ‘(default-value 'electric-indent-mode)’.

The mode’s hook is called both when the mode is enabled and when it is
disabled.

Global minor mode file-name-shadow-mode

File-Name-Shadow minor mode (no indicator):
Toggle file-name shadowing in minibuffers (File-Name Shadow mode).

File-Name Shadow mode is a global minor mode.  When enabled, any
part of a filename being read in the minibuffer that would be
ignored (because the result is passed through
‘substitute-in-file-name’) is given the properties in
‘file-name-shadow-properties’, which can be used to make that
portion dim, invisible, or otherwise less visually noticeable.

This is a global minor mode.  If called interactively, toggle the
‘File-Name-Shadow mode’ mode.  If the prefix argument is positive,
enable the mode, and if it is zero or negative, disable the mode.

If called from Lisp, toggle the mode if ARG is ‘toggle’.  Enable the
mode if ARG is nil, omitted, or is a positive number.  Disable the mode
if ARG is a negative number.

To check whether the minor mode is enabled in the current buffer,
evaluate ‘(default-value 'file-name-shadow-mode)’.

The mode’s hook is called both when the mode is enabled and when it is
disabled.

Global minor mode global-eldoc-mode

Global-Eldoc minor mode (no indicator):
Toggle Eldoc mode in many buffers.
Specifically, Eldoc mode is enabled in all buffers where
‘turn-on-eldoc-mode’ would do it.

With prefix ARG, enable Global Eldoc mode if ARG is positive; otherwise,
disable it.

If called from Lisp, toggle the mode if ARG is ‘toggle’.
Enable the mode if ARG is nil, omitted, or is a positive number.
Disable the mode if ARG is a negative number.

See ‘eldoc-mode’ for more information on Eldoc mode.

Global minor mode gpm-mouse-mode

Gpm-Mouse minor mode (no indicator):
Toggle mouse support in GNU/Linux consoles (GPM Mouse mode).

This allows the use of the mouse when operating on a GNU/Linux console,
in the same way as you can use the mouse under X11.
It relies on the ‘gpm’ daemon being activated.

Note that when ‘gpm-mouse-mode’ is enabled, you cannot use the
mouse to transfer text between Emacs and other programs which use
GPM.  This is due to limitations in GPM and the Linux kernel.

This is a global minor mode.  If called interactively, toggle the
‘Gpm-Mouse mode’ mode.  If the prefix argument is positive, enable the
mode, and if it is zero or negative, disable the mode.

If called from Lisp, toggle the mode if ARG is ‘toggle’.  Enable the
mode if ARG is nil, omitted, or is a positive number.  Disable the mode
if ARG is a negative number.

To check whether the minor mode is enabled in the current buffer,
evaluate ‘(default-value 'gpm-mouse-mode)’.

The mode’s hook is called both when the mode is enabled and when it is
disabled.

Global minor mode line-number-mode

Line-Number minor mode (no indicator):
Toggle line number display in the mode line (Line Number mode).

Line numbers do not appear for very large buffers and buffers
with very long lines; see variables ‘line-number-display-limit’
and ‘line-number-display-limit-width’.

See ‘mode-line-position-line-format’ for how this number is
presented.

This is a global minor mode.  If called interactively, toggle the
‘Line-Number mode’ mode.  If the prefix argument is positive, enable the
mode, and if it is zero or negative, disable the mode.

If called from Lisp, toggle the mode if ARG is ‘toggle’.  Enable the
mode if ARG is nil, omitted, or is a positive number.  Disable the mode
if ARG is a negative number.

To check whether the minor mode is enabled in the current buffer,
evaluate ‘(default-value 'line-number-mode)’.

The mode’s hook is called both when the mode is enabled and when it is
disabled.

Global minor mode minibuffer-nonselected-mode

Minibuffer-Nonselected minor mode (no indicator):
Minor mode to warn about non-selected active minibuffer window.

Use the face ‘minibuffer-nonselected’ to highlight the contents of the
minibuffer window when the minibuffer remains active but its window is
no longer selected.

This is a global minor mode.  If called interactively, toggle the
‘Minibuffer-Nonselected mode’ mode.  If the prefix argument is positive,
enable the mode, and if it is zero or negative, disable the mode.

If called from Lisp, toggle the mode if ARG is ‘toggle’.  Enable the
mode if ARG is nil, omitted, or is a positive number.  Disable the mode
if ARG is a negative number.

To check whether the minor mode is enabled in the current buffer,
evaluate ‘(default-value 'minibuffer-nonselected-mode)’.

The mode’s hook is called both when the mode is enabled and when it is
disabled.

Global minor mode minibuffer-regexp-mode

Minibuffer-Regexp minor mode (no indicator):
Minor mode for editing regular expressions in the minibuffer.

Highlight parens via ‘show-paren-mode’ and ‘blink-matching-paren’
in a user-friendly way, avoid reporting alleged paren mismatches
and make sexp navigation more intuitive.

The list of prompts activating this mode in specific minibuffer
interactions is customizable via ‘minibuffer-regexp-prompts’.

This is a global minor mode.  If called interactively, toggle the
‘Minibuffer-Regexp mode’ mode.  If the prefix argument is positive,
enable the mode, and if it is zero or negative, disable the mode.

If called from Lisp, toggle the mode if ARG is ‘toggle’.  Enable the
mode if ARG is nil, omitted, or is a positive number.  Disable the mode
if ARG is a negative number.

To check whether the minor mode is enabled in the current buffer,
evaluate ‘(default-value 'minibuffer-regexp-mode)’.

The mode’s hook is called both when the mode is enabled and when it is
disabled.

Global minor mode mouse-wheel-mode

Mouse-Wheel minor mode (no indicator):
Toggle mouse wheel support (Mouse Wheel mode).

This is a global minor mode.  If called interactively, toggle the
‘Mouse-Wheel mode’ mode.  If the prefix argument is positive, enable the
mode, and if it is zero or negative, disable the mode.

If called from Lisp, toggle the mode if ARG is ‘toggle’.  Enable the
mode if ARG is nil, omitted, or is a positive number.  Disable the mode
if ARG is a negative number.

To check whether the minor mode is enabled in the current buffer,
evaluate ‘(default-value 'mouse-wheel-mode)’.

The mode’s hook is called both when the mode is enabled and when it is
disabled.

Global minor mode show-paren-mode

Show-Paren minor mode (no indicator):
Toggle visualization of matching parens (Show Paren mode).

When enabled, any matching parenthesis is highlighted in ‘show-paren-style’
after ‘show-paren-delay’ seconds of Emacs idle time.

Also see ‘show-paren-predicate’, which controls which buffers
this mode is enabled in.

This is a global minor mode.  To toggle the mode in a single buffer,
use ‘show-paren-local-mode’.

This is a global minor mode.  If called interactively, toggle the
‘Show-Paren mode’ mode.  If the prefix argument is positive, enable the
mode, and if it is zero or negative, disable the mode.

If called from Lisp, toggle the mode if ARG is ‘toggle’.  Enable the
mode if ARG is nil, omitted, or is a positive number.  Disable the mode
if ARG is a negative number.

To check whether the minor mode is enabled in the current buffer,
evaluate ‘(default-value 'show-paren-mode)’.

The mode’s hook is called both when the mode is enabled and when it is
disabled.

Global minor mode tooltip-mode

Tooltip minor mode (no indicator):
Toggle Tooltip mode.

When this global minor mode is enabled, Emacs displays help
text (e.g. for buttons and menu items that you put the mouse on)
in a pop-up window.

When Tooltip mode is disabled, Emacs displays help text in the
echo area, instead of making a pop-up window.

This is a global minor mode.  If called interactively, toggle the
‘Tooltip mode’ mode.  If the prefix argument is positive, enable the
mode, and if it is zero or negative, disable the mode.

If called from Lisp, toggle the mode if ARG is ‘toggle’.  Enable the
mode if ARG is nil, omitted, or is a positive number.  Disable the mode
if ARG is a negative number.

To check whether the minor mode is enabled in the current buffer,
evaluate ‘(default-value 'tooltip-mode)’.

The mode’s hook is called both when the mode is enabled and when it is
disabled.

Global minor mode windmove-mode

Windmove minor mode (no indicator):
Global minor mode for default windmove commands.

This is a global minor mode.  If called interactively, toggle the
‘Windmove mode’ mode.  If the prefix argument is positive, enable the
mode, and if it is zero or negative, disable the mode.

If called from Lisp, toggle the mode if ARG is ‘toggle’.  Enable the
mode if ARG is nil, omitted, or is a positive number.  Disable the mode
if ARG is a negative number.

To check whether the minor mode is enabled in the current buffer,
evaluate ‘(default-value 'windmove-mode)’.

The mode’s hook is called both when the mode is enabled and when it is
disabled.

POINT=1
LOCAL=t
