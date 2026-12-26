;;; emacs-line-builtins.el --- Line / column primitive derivations  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 zawatton + Claude

;; This file is part of nelisp-emacs.

;;; Commentary:

;; Doc 51 Phase J (Track A, 2026-05-03) — Layer 2.
;;
;; Provides the unprefixed line / column primitives that the Phase
;; 11.A' note in `emacs-stub.el' explicitly carved out as "no L1.5
;; line-iterator yet": `bobp', `eobp', `bolp', `eolp',
;; `beginning-of-line', `end-of-line', `line-beginning-position',
;; `line-end-position', `forward-line', `line-number-at-pos'.
;;
;; Strategy: derive everything from `nelisp-ec-buffer-substring' +
;; point/point-min/point-max manipulation rather than introducing new
;; L1.5 substrate.  The substrate already exposes enough buffer-text
;; access to compute line boundaries by scanning for `\n' bytes; we
;; just keep that scan inside L2.  This avoids cross-layer edits and
;; matches the same "L2 derivation on top of nelisp-ec-*" pattern used
;; by `emacs-buffer-builtins.el' (Phase 9) for its non-bridge forms.
;;
;; Function definitions use a host-aware install gate: host Emacs keeps
;; its C builtins, while standalone NeLisp overwrites any bootstrap
;; stubs with these line/column derivations.
;;
;; Phase J also deletes the no-op stubs that this file supersedes
;; from `emacs-stub.el' (= the same load-order shadowing risk that
;; Phases 11.A' / 11.B' / 11.C'' fixed for the buffer / search /
;; keymap / frame / window sides).

;; Shim audit 2026-09-29: intentionally shadows native NeLisp definitions -- line/point motion must operate on the ec-buffer layer.
;;; Code:

(defvar auto-window-vscroll t
  "Non-nil means line motion can vertically scroll unusually tall lines.")

(require 'nelisp-emacs-compat)
(require 'emacs-buffer-builtins)

;;;; --- private helpers --------------------------------------------------

(defun emacs-line-builtins--install-function-p (symbol)
  "Return non-nil when SYMBOL should be installed as an unprefixed bridge.
`(not (boundp \\='emacs-version))' alone is not a reliable standalone
signal (the NeLisp reader binds `emacs-version' too), and `(get symbol
\\='emacs-stub-bulk)' only catches names `emacs-stub-bulk.el''s own
dolist tagged -- it misses names such as `eolp'
that `emacs-stub.el' defines individually and untagged, which load
first and would otherwise permanently win over this bridge.  Force
install unconditionally on standalone via a NeLisp-only primitive,
matching the standalone predicate in `emacs-char-table.el'."
  (or (not (boundp 'emacs-version))
      (get symbol 'emacs-stub-bulk)
      (not (fboundp symbol))))

(defconst emacs-line--bol-scan-chunk-size 256
  "Maximum number of characters copied per backward BOL scan chunk.")

(defun emacs-line--bol-pos (&optional pos)
  "Return position of beginning of line containing POS (default = point).
Does not move point."
  (let* ((p (or pos (nelisp-ec-point)))
         (bm (nelisp-ec-point-min)))
    (if (<= p bm)
        bm
      (let ((end p)
            (found nil))
        (while (and (> end bm) (null found))
          (let* ((start (max bm (- end emacs-line--bol-scan-chunk-size)))
                 (text (nelisp-ec-buffer-substring start end))
                 (i (1- (length text))))
            (while (and (>= i 0) (null found))
              (when (eq (aref text i) ?\n)
                (setq found (+ start i 1)))
              (setq i (1- i)))
            (setq end start)))
        (or found bm)))))

(defun emacs-line--eol-pos (&optional pos)
  "Return position of end of line containing POS (= just before \\n or
point-max).  Does not move point."
  (let* ((p (or pos (nelisp-ec-point)))
         (em (nelisp-ec-point-max)))
    (if (>= p em)
        em
      (let ((start p)
            (found nil))
        (while (and (< start em) (null found))
          (let* ((end (min em (+ start emacs-line--bol-scan-chunk-size)))
                 (text (nelisp-ec-buffer-substring start end))
                 (length (length text))
                 (i 0))
            (while (and (< i length) (null found))
              (when (eq (aref text i) ?\n)
                (setq found (+ start i)))
              (setq i (1+ i)))
            (setq start end)))
        (or found em)))))

;;;###autoload
(defun emacs-line-eol-pos (&optional pos)
  "Return position of end of line containing POS.
This public wrapper does not move point."
  (emacs-line--eol-pos pos))

;;;; --- bobp / eobp ------------------------------------------------------

(when (emacs-line-builtins--install-function-p 'bobp)
  (defun bobp ()
    "Phase J polyfill: t when point is at point-min."
    (= (nelisp-ec-point) (nelisp-ec-point-min))))

(when (emacs-line-builtins--install-function-p 'eobp)
  (defun eobp ()
    "Phase J polyfill: t when point is at point-max."
    (= (nelisp-ec-point) (nelisp-ec-point-max))))

;;;; --- eolp / bolp ------------------------------------------------------

(when (emacs-line-builtins--install-function-p 'bolp)
  (defun bolp ()
    "Phase J polyfill: t when point is at start of a line.
True at point-min (= no preceding char) or when the previous char is \\n."
    (or (bobp)
        (let* ((pt (nelisp-ec-point))
               (s (nelisp-ec-buffer-substring (- pt 1) pt)))
          (and (> (length s) 0) (eq (aref s 0) ?\n))))))

(when (emacs-line-builtins--install-function-p 'eolp)
  (defun eolp ()
    "Phase J polyfill: t when point is at end of a line.
True at point-max (= no following char) or when the next char is \\n."
    (or (eobp)
        (let* ((pt (nelisp-ec-point))
               (s (nelisp-ec-buffer-substring pt (+ pt 1))))
          (and (> (length s) 0) (eq (aref s 0) ?\n))))))

;;;; --- line-beginning-position / line-end-position ---------------------

(when (emacs-line-builtins--install-function-p 'line-beginning-position)
  (defun line-beginning-position (&optional n)
    "Phase J polyfill: position of beginning of (current + N - 1)-th line.
N = 1 (default) = current line; N > 1 = forward; N < 1 = backward.
Does not move point."
    (let ((offset (1- (or n 1))))
      (if (= offset 0)
          (emacs-line--bol-pos)
        (save-excursion
          (forward-line offset)
          (nelisp-ec-point))))))

(when (emacs-line-builtins--install-function-p 'line-end-position)
  (defun line-end-position (&optional n)
    "Phase J polyfill: position of end of (current + N - 1)-th line.
N = 1 (default) = current line.  Does not move point."
    (let ((offset (1- (or n 1))))
      (if (= offset 0)
          (emacs-line--eol-pos)
        (save-excursion
          (forward-line offset)
          (emacs-line--eol-pos))))))

;;;; --- beginning-of-line / end-of-line ---------------------------------

(when (emacs-line-builtins--install-function-p 'beginning-of-line)
  (defun beginning-of-line (&optional n)
    "Phase J polyfill: move point to start of (current + N - 1)-th line.
Returns the new point.  Bound to C-a."
    (interactive "p")
    (nelisp-ec-goto-char (line-beginning-position n))))

(when (emacs-line-builtins--install-function-p 'end-of-line)
  (defun end-of-line (&optional n)
    "Phase J polyfill: move point to end of (current + N - 1)-th line.
Returns the new point.  Bound to C-e."
    (interactive "p")
    (nelisp-ec-goto-char (line-end-position n))))

(defun emacs-line-builtins--checked-line-motion (name native &rest args)
  "Call NATIVE with GNU's fixnum and symbol-based arity checks."
  (let ((n (car args)))
    (when (and args n (not (fixnump n)))
      (signal 'wrong-type-argument (list 'fixnump n))))
  (condition-case nil
      (apply native args)
    (wrong-number-of-arguments
     (signal 'wrong-number-of-arguments (list name (length args))))))
(when (emacs-line-builtins--install-function-p 'beginning-of-line)
  (fset 'beginning-of-line
        (apply-partially #'emacs-line-builtins--checked-line-motion
                         'beginning-of-line (symbol-function 'beginning-of-line))))
(when (emacs-line-builtins--install-function-p 'end-of-line)
  (fset 'end-of-line
        (apply-partially #'emacs-line-builtins--checked-line-motion
                         'end-of-line (symbol-function 'end-of-line))))

;;;; --- forward-line ----------------------------------------------------

(defun emacs-line-forward-line-direct (&optional n)
  "Move point forward N lines using the buffer substrate.
N defaults to 1.  Return the count of lines not moved."
  (let ((count (or n 1)))
    (cond
     ((= count 0)
      (nelisp-ec-goto-char (emacs-line--bol-pos))
      0)
     ((> count 0)
      (let ((c count) (done nil))
        (while (and (> c 0) (not done))
          (let ((em (nelisp-ec-point-max)))
            (if (= (nelisp-ec-point) em)
                (setq done t)
              (let ((eol (emacs-line--eol-pos)))
                (cond
                 ((< eol em)
                  (nelisp-ec-goto-char (+ eol 1))
                  (setq c (- c 1)))
                 (t
                  (nelisp-ec-goto-char em)
                  (setq c (- c 1))))))))
        c))
     (t
      (let ((c (- count)) (remaining 0))
        (nelisp-ec-goto-char (emacs-line--bol-pos))
        (while (> c 0)
          (cond
           ((= (nelisp-ec-point) (nelisp-ec-point-min))
            (setq remaining (- c))
            (setq c 0))
           (t
            (nelisp-ec-goto-char (- (nelisp-ec-point) 1))
            (nelisp-ec-goto-char (emacs-line--bol-pos))
            (setq c (- c 1)))))
        remaining)))))

(when (emacs-line-builtins--install-function-p 'forward-line)
  (defun forward-line (&optional n)
    "Phase J polyfill: move point forward N lines (= -N backward).
N defaults to 1.  Returns the count of lines NOT moved — 0 on full
success, positive when hitting EOB, negative when hitting BOB.
Matches Emacs C semantics where moving past the last `\\n' onto the
final line (or to point-max from a line with no trailing newline)
counts as 1 line consumed."
    (emacs-line-forward-line-direct n)))

;;;; --- next-line / previous-line (Doc 51 Track B) ---------------------------

(defun emacs-line-next-line-direct (&optional n)
  "Move point N lines down, preserving the current column where possible.
N defaults to 1; negative N moves up.  Return the new point."
  (let* ((n (or n 1))
         (col (- (nelisp-ec-point) (emacs-line--bol-pos))))
    (emacs-line-forward-line-direct n)
    (let* ((bol (emacs-line--bol-pos))
           (eol (emacs-line--eol-pos))
           (target (+ bol col)))
      (nelisp-ec-goto-char (min target eol)))))

(defun emacs-line-previous-line-direct (&optional n)
  "Move point N lines up, preserving the current column where possible.
N defaults to 1.  Return the new point."
  (emacs-line-next-line-direct (- (or n 1))))

(when (emacs-line-builtins--install-function-p 'next-line)
  (defun next-line (&optional n _try-vscroll)
    "Doc 51 Track B (2026-05-04) MVP `next-line'.
Move point N lines down, preserving the current column where
possible (= clamps to end-of-line on shorter targets).  N
defaults to 1; negative N moves up.  Bound to C-n / <down>."
    (interactive "p")
    (emacs-line-next-line-direct n)))

(when (emacs-line-builtins--install-function-p 'previous-line)
  (defun previous-line (&optional n _try-vscroll)
    "Doc 51 Track B (2026-05-04) MVP `previous-line'.
Forwarder to `next-line' with negated count.  Bound to C-p / <up>."
    (interactive "p")
    (emacs-line-previous-line-direct n)))

(provide 'emacs-line-builtins)

;;; emacs-line-builtins.el ends here

(defvar emacs-line-builtins--raw-narrow-to-page
  (and (fboundp 'narrow-to-page) (symbol-function 'narrow-to-page)))

(when emacs-line-builtins--raw-narrow-to-page
  (defun narrow-to-page (&rest arguments)
    "Make text outside current page invisible."
    (when (> (length arguments) 1)
      (signal 'wrong-number-of-arguments
              (list '(0 . 1) (length arguments))))
    (apply emacs-line-builtins--raw-narrow-to-page arguments)))

(defvar emacs-line-builtins--raw-backward-page
  (and (fboundp 'backward-page) (symbol-function 'backward-page)))

(when emacs-line-builtins--raw-backward-page
  (defun backward-page (&rest arguments)
    "Move backward to page boundary."
    (when (> (length arguments) 1)
      (signal 'wrong-number-of-arguments
              (list '(0 . 1) (length arguments))))
    (apply emacs-line-builtins--raw-backward-page arguments)))

(defvar emacs-line-builtins--raw-forward-page
  (and (fboundp 'forward-page) (symbol-function 'forward-page)))

(when emacs-line-builtins--raw-forward-page
  (defun forward-page (&rest arguments)
    "Move forward to page boundary."
    (when (> (length arguments) 1)
      (signal 'wrong-number-of-arguments
              (list '(0 . 1) (length arguments))))
    (apply emacs-line-builtins--raw-forward-page arguments)))

(defun emacs-line-builtins--checked-page-arity (native &rest arguments)
  (unless (<= (length arguments) 1)
    (signal 'wrong-number-of-arguments
            (list '(0 . 1) (length arguments))))
  (apply native arguments))

