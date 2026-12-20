;;; par-bytecode-column.el --- The current-column opcode against the function -*- lexical-binding: t; -*-
;; Byte code runs `current-column' as an opcode.  Its answer must be the same
;; as GNU's for every character, not only for ASCII and CJK text.
(require 'bytecomp)
(defvar pbc-byte (byte-compile '(lambda () (current-column))))
(defun pbc-line (tag value) (princ (format "%s %S\n" tag value)))
(dolist (s '("" "abc" "\tab" "a\tb" "\u2014" "\u2192" "\u2460" "\u03bd" "\u2206" "\u3042" "a\u2014b" "\u3042\u2014\u3044"
             "\t\u2192" "e\u0301" "\u200b" "\U0001f600" "\x01" "\x7f" "\uff71" "\uff21" "\u3099" "\u302a" "\u303f" "\u3000\u3001\u300c"
             "\u30a2\u30fc" "\u4e00\u9fa5" "\u4dc0" "\uac00" "\u00e9" "\u2500"))
  (with-temp-buffer
    (insert s)
    (pbc-line 'text (list s (funcall pbc-byte) (string-width s)))
    ;; The gap inside the text, and point before it.
    (insert "\u6f22x") (goto-char (1+ (length s)))
    (pbc-line 'gap (funcall pbc-byte))))
(with-temp-buffer
  (insert "\u3042\u3044\u2192\u3046abc") (narrow-to-region 2 6) (goto-char 5)
  (pbc-line 'narrowed (funcall pbc-byte))
  (widen) (setq tab-width 3) (goto-char 1) (insert "x\t") (pbc-line 'tab3 (funcall pbc-byte)))
(with-temp-buffer (set-buffer-multibyte nil) (insert "ab\351") (pbc-line 'unibyte (funcall pbc-byte)))
;; Every character from U+00A0 to U+FFFF: the opcode and `char-width' agree.
(with-temp-buffer
  (let ((c 160) (bad 0))
    (while (< c 65536)
      (unless (<= #xd800 c #xdfff)
        (erase-buffer) (insert c)
        (unless (= (funcall pbc-byte) (char-width c)) (setq bad (1+ bad))))
      (setq c (1+ c)))
    (pbc-line 'mismatches bad)))
(with-temp-buffer
  (setq fill-column 72) (insert "\u3042\u3042\u3042 \u2014 abc\u3042\u3042") (center-line)
  (pbc-line 'center (current-indentation)))
(with-temp-buffer
  (setq fill-column 41) (insert "\u3042\u3042\u3042\u3042\u2192" (make-string 60 ?\u3042)) (fill-region (point-min) (point-max))
  (pbc-line 'fill (mapcar #'length (split-string (buffer-string) "\n"))))
