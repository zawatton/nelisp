# Known GNU compatibility defects

### GNU-CL-HEAD-FIELDS

`cl-defmethod` will dispatch `(head VALUE ...)` on `VALUE` and accept the trailing fields during expansion. [GNU Emacs 31.1 cl-generic.el:1405–1415](https://github.com/emacs-mirror/emacs/blob/emacs-31.1/lisp/emacs-lisp/cl-generic.el#L1405-L1415)

### GNU-CL-METHOD-QUALIFIERS

`cl-defmethod` will retain custom qualifiers at expansion and let `cl-generic-combine-methods` determine their meaning. [GNU Emacs 31.1 cl-generic.el:567–574,595–598](https://github.com/emacs-mirror/emacs/blob/emacs-31.1/lisp/emacs-lisp/cl-generic.el#L567-L598)

### GNU-NETWORK-PEER-METADATA

`make-network-process` will obtain the accepted peer's host and port from the socket, include both in the child name returned by `process-name`, and include the host in the GNU acceptance and open callback text. [GNU Emacs 31.1 process.c:5019–5042,5172–5180](https://github.com/emacs-mirror/emacs/blob/emacs-31.1/src/process.c#L5019-L5180)

### bare-reader-buffer-forms

Buffer forms of the substrate corpus that the bare reader (no editor library) answers differently. `eval-elisp-source` without its artifact cache lacks the prelude's buffer functions. In bare `target/nelisp`, `insert` runs no change hooks, `text-properties-at` checks neither the narrowing nor a dead buffer, and `combine-after-change-execute` is missing. The editor runtime (`bin/nemacs --batch`) gives GNU's answer for forms 81, 84 and 85 (checked 2026-12-24).

### regexp-size-limit

The native regexp compiler has its own size limits. Some patterns for which GNU Emacs signals `(invalid-regexp "Regular expression too big")`, such as an alternation of 8,000 short words, compile and match in NeLisp. Patterns beyond the limits of NeLisp signal the same error. [GNU Emacs 31.1 regex-emacs.c](https://github.com/emacs-mirror/emacs/blob/emacs-31.1/src/regex-emacs.c)

### regexp-plain-unibyte-wide-case

Under a case table that maps an ASCII character to a character past 255, GNU Emacs truncates the translated pattern of a plain regexp (one without special characters) when it searches a unibyte buffer, so `x` is never found there. NeLisp finds it. With an image between 128 and 255 GNU's backward search of `x+` in a unibyte buffer misses a match that NeLisp finds. After a failing search with a count above 1, GNU keeps the old match data for plain patterns with a non-ASCII image; NeLisp keeps those of the last match found.

### regexp-class-pattern-cache

GNU Emacs reuses a compiled pattern without folding when only the case table has changed, so `[[:upper:]]` directly after `set-case-table`, or in a buffer with another case table, may answer for the previous table until the pattern leaves the cache of 20 patterns. NeLisp compiles such a pattern again and answers for the table in force. The tests flush GNU's cache first.

### regexp-simple-search-count

A search for plain text with a COUNT above 1 that fails after some matches leaves the match data of the last match. GNU Emacs does the same with its fast search, but its simple search, which it uses under a case table that maps an ASCII letter of the text to a non-ASCII character, leaves the match data alone.

### case-table-changed-in-place

After `set-case-syntax-pair` on the case table of a buffer, folding searches in that buffer use the new pairs at once. GNU Emacs computes the canonical table in `set-case-table` and searches with the old one until then.

### regexp-wide-image-fastmap

Under a case table whose image of an ASCII character is wide, GNU Emacs reads outside its 256-byte first-character map in a backward search of unibyte text, so the answer depends on unrelated memory; and a backward search for a literal whose image is Latin-1 refuses the literal itself. NeLisp finds the match. The same holds for `\=` as the first element.

### regexp-nonascii-class-wide-image

In unibyte text under such a table, GNU Emacs asks `[:nonascii:]` and `[:multibyte:]` about the wide image of an ASCII character, so `looking-at` accepts it while a search does not start there. NeLisp asks about the character itself.

### regexp-category-pattern-cache

GNU Emacs keeps a compiled pattern whose first-character map was made with the previous category table, so a search with `\cX` directly after `modify-category-entry` may still answer for the old table until the pattern leaves the cache of 20 patterns. NeLisp reads the category table at every search and answers for the current one. `test/par-rx-route-zero.el` empties the cache of GNU before such comparisons. [GNU Emacs 31.1 search.c, compile_pattern](https://github.com/emacs-mirror/emacs/blob/emacs-31.1/src/search.c)

### coding-cjk-charsets-missing

`(encode-coding-string "中" 'big5)` gives bytes in GNU Emacs. NeLisp signals `coding-system-error` for big5, gb2312, gbk, gb18030, euc-kr and utf-7. The Japanese codecs also lack some JIS characters: `(encode-coding-string "€" 'shift_jis)` differs.

### coding-raw-bytes-iso2022-utf16

Raw bytes such as `"\x80\xff"` do not round-trip as in GNU Emacs through iso-2022-jp, euc-jp and utf-16. `(decode-coding-string "\e$B$\"\e(B" 'iso-2022-jp)` does not report the line-end type in `last-coding-system-used`, and utf-16 decoding of an odd number of bytes differs.

### coding-detection-order

`(detect-coding-string "\244\242")` lists `emacs-mule-unix` after `iso-latin-1-unix`; GNU Emacs does not list it. `undecided` detection of a string with a UTF-16 BOM differs.

### autosave-modified-flag

After `(do-auto-save)`, `(buffer-modified-p)` is `autosaved` in GNU Emacs and t in NeLisp: there is no auto-save modification tick.

### call-process-directory-program

`(call-process ".")` signals `(file-error "Searching for program" "Is a directory" ".")` in GNU Emacs and `file-missing` in NeLisp.

### insert-file-contents-cut-character

`insert-file-contents` of a byte range that cuts a multibyte character detects a coding system for the fragment in GNU Emacs; NeLisp decodes it as UTF-8.
