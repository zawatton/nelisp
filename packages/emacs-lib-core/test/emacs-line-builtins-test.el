;;; emacs-line-builtins-test.el --- ERT for emacs-line-builtins  -*- lexical-binding: t; -*-

;;; Commentary:

;; Tests for the Layer 2 line / column derivation module.  Under host
;; Emacs the host-aware install gate skips the polyfills, so the public
;; unprefixed symbols stay bound to host C builtins that have no
;; awareness of the `nelisp-ec' substrate.  Standalone NeLisp overwrites
;; bootstrap stubs with the polyfills.  Therefore behavioural
;; tests run against:
;;
;;   (a) The two ungated helpers — `emacs-line--bol-pos' /
;;       `emacs-line--eol-pos' — which always exercise the L2 logic.
;;   (b) Synthetic copies of the polyfill bodies invoked as lambdas
;;       referring to the substrate, so we pin the polyfill's
;;       semantics regardless of host vs. standalone NeLisp.
;;
;; Featurep / fboundp parity is checked separately.

;;; Code:

(require 'ert)
(require 'emacs-line-builtins)
(require 'emacs-cc-indent-1)
(require 'emacs-edit-builtins)
(require 'emacs-cc-search-1)
(require 'cl-lib)

(defvar emacs-redisplay--ml-line-index)
(declare-function emacs-redisplay--ml-line "emacs-redisplay" (buffer))

(ert-deftest emacs-line-builtins-test/gui-decorated-motion-uses-display-motion ()
  "A decorated GUI row must use vertical motion, not the logical-line walker."
  (with-temp-buffer
    (insert "first\nsecond\nthird\n")
    (put-text-property 1 2 'display "F")
    (goto-char 15)
    (let ((noninteractive nil)
          (line-move-ignore-invisible t)
          (selective-display nil)
          (goal-column 0)
          (last-command nil)
          (emacs-edit--line-goal-column nil)
          (walked nil)
          (motion-argument nil)
          (had-paint (fboundp 'nelisp-gui-frontend--paint))
          (old-paint (and (fboundp 'nelisp-gui-frontend--paint)
                          (symbol-function 'nelisp-gui-frontend--paint))))
      (unwind-protect
          (progn
            (fset 'nelisp-gui-frontend--paint #'ignore)
            (cl-letf (((symbol-function 'emacs-redisplay--standard-buffer-p)
                       (lambda (_buffer) t))
                      ((symbol-function 'emacs-edit--visible-display-decoration-p)
                       (lambda () t))
                      ((symbol-function 'emacs-redisplay-move-point-vertically)
                       (lambda (column count)
                         (setq motion-argument (cons column count))
                         (goto-char 8)
                         count))
                      ((symbol-function 'emacs-redisplay--move-by-visible-lines)
                       (lambda (&rest _args) (setq walked t) 2))
                      ((symbol-function 'vertical-motion)
                       (lambda (&rest _args) (ert-fail "display matrix motion was skipped"))))
              (emacs-edit-previous-line 1))
            (should-not walked)
            (should (equal motion-argument '(0 . -1)))
            (should (= (point) 8)))
        (if had-paint
            (fset 'nelisp-gui-frontend--paint old-paint)
          (fmakunbound 'nelisp-gui-frontend--paint))))))

(ert-deftest emacs-line-builtins-test/sparse-index-reuses-checkpoints-for-character-edits ()
  "Ordinary edits shift sparse checkpoints in place without rebuilding them."
  (require 'emacs-redisplay)
  (with-temp-buffer
    (dotimes (_ 1200) (insert "abcdefgh\n"))
    (goto-char 8500)
    (emacs-redisplay--ml-line (current-buffer))
    (let* ((index emacs-redisplay--ml-line-index)
           (first (aref index 0))
           (last (aref index (1- (length index))))
           (last-position (car last)))
      (goto-char 2)
      (insert "x")
      (should (eq index emacs-redisplay--ml-line-index))
      (should (eq first (aref index 0)))
      (should (eq last (aref index (1- (length index)))))
      (should (= (1+ last-position) (car last)))
      (goto-char 2)
      (delete-char 1)
      (should (eq index emacs-redisplay--ml-line-index))
      (should (= last-position (car last)))
      (goto-char 8500)
      (should (= (line-number-at-pos)
                 (emacs-redisplay--ml-line (current-buffer)))))))

(ert-deftest emacs-line-builtins-test/newline-cache-created-lazily ()
  (with-temp-buffer
    (let ((cache-long-scans t))
      (should-not (newline-cache-check))
      (forward-line 0)
      (should (equal (newline-cache-check) [[] []])))))

(ert-deftest emacs-line-builtins-test/newline-cache-edits-and-narrowing ()
  (with-temp-buffer
    (let ((cache-long-scans t))
      (insert "é\nb\nc\n") (goto-char 1) (end-of-line)
      (should (equal (newline-cache-check) [[2 4 6] [2 4 6]]))
      (goto-char 1) (insert "z\n")
      (should (equal (newline-cache-check) [[2 4 6 8] [2 4 6 8]]))
      (narrow-to-region 3 7)
      (should (equal (newline-cache-check) [[4 6] [4 6]]))
      (let ((cache-long-scans nil)) (should-not (newline-cache-check))))))

(ert-deftest emacs-line-builtins-test/newline-cache-buffer-policy ()
  (with-temp-buffer
    (let ((cache-long-scans t))
      (insert "a\n") (forward-line 0)
      (let ((result (newline-cache-check)))
        (aset (aref result 0) 0 99)
        (should (equal (newline-cache-check (current-buffer)) [[2] [2]])))
      (let ((cache-long-scans nil)) (forward-line 0))
      (should-not (newline-cache-check)))))

(ert-deftest emacs-line-builtins-test/newline-cache-buffer-lifetime ()
  (let ((dead (generate-new-buffer "newline-cache-dead")))
    (kill-buffer dead)
    (should-not (newline-cache-check dead)))
  (with-temp-buffer
    (forward-line 0)
    (kill-all-local-variables)
    (should (equal (newline-cache-check) [[] []]))))

(defmacro emacs-line-builtins-test--with-fresh-buffer (text &rest body)
  "Run BODY against a fresh nelisp-ec buffer pre-filled with TEXT."
  (declare (indent 1) (debug (form body)))
  (let ((buf (make-symbol "buf")))
    `(let ((nelisp-ec--buffers nil)
           (nelisp-ec--current-buffer nil)
           (nelisp-ec--match-data nil))
       (let ((,buf (nelisp-ec-generate-new-buffer "line")))
         (unwind-protect
             (nelisp-ec-with-current-buffer ,buf
               (nelisp-ec-insert ,text)
               (nelisp-ec-goto-char (nelisp-ec-point-min))
               ,@body)
           (nelisp-ec-kill-buffer ,buf))))))

;;;; Polyfill body lambdas (= literal copies of `emacs-line-builtins.el'
;;;; gated forms, so we can exercise the substrate path even when the
;;;; host's C builtin shadows the unprefixed name).

(defvar emacs-line-builtins-test--bobp
  (lambda () (= (nelisp-ec-point) (nelisp-ec-point-min))))
(defvar emacs-line-builtins-test--eobp
  (lambda () (= (nelisp-ec-point) (nelisp-ec-point-max))))
(defvar emacs-line-builtins-test--bolp
  (lambda ()
    (or (funcall emacs-line-builtins-test--bobp)
        (let* ((pt (nelisp-ec-point))
               (s (nelisp-ec-buffer-substring (- pt 1) pt)))
          (and (> (length s) 0) (eq (aref s 0) ?\n))))))
(defvar emacs-line-builtins-test--eolp
  (lambda ()
    (or (funcall emacs-line-builtins-test--eobp)
        (let* ((pt (nelisp-ec-point))
               (s (nelisp-ec-buffer-substring pt (+ pt 1))))
          (and (> (length s) 0) (eq (aref s 0) ?\n))))))

;;;; A. Load cleanly + fboundp parity

(ert-deftest emacs-line-builtins-test/require-loads-cleanly ()
  (should (featurep 'emacs-line-builtins))
  (dolist (sym '(bobp eobp bolp eolp
                 line-beginning-position line-end-position
                 beginning-of-line end-of-line
                 forward-line line-number-at-pos))
    (should (fboundp sym)))
  (should (fboundp 'emacs-line--bol-pos))
  (should (fboundp 'emacs-line--eol-pos))
  (should (fboundp 'emacs-line-forward-line-direct))
  (should (fboundp 'emacs-line-next-line-direct))
  (should (fboundp 'emacs-line-previous-line-direct)))

;;;; B. emacs-line--bol-pos / --eol-pos helper (= ungated, always runs L2 body)

(ert-deftest emacs-line-builtins-test/bol-eol-helpers-find-line-bounds ()
  (emacs-line-builtins-test--with-fresh-buffer "alpha\nbeta\ngamma"
    ;; "alpha\nbeta\ngamma" — 1-indexed positions:
    ;; a=1 l=2 p=3 h=4 a=5 \n=6 b=7 e=8 t=9 a=10 \n=11 g=12 a=13 m=14 m=15 a=16
    (should (= 1 (emacs-line--bol-pos 1)))
    (should (= 1 (emacs-line--bol-pos 3)))
    (should (= 1 (emacs-line--bol-pos 6)))
    (should (= 7 (emacs-line--bol-pos 7)))
    (should (= 6 (emacs-line--eol-pos 3)))
    (should (= 7 (emacs-line--bol-pos 8)))
    (should (= 11 (emacs-line--eol-pos 8)))
    (should (= 12 (emacs-line--bol-pos 14)))
    (should (= 17 (emacs-line--eol-pos 14)))))

(ert-deftest emacs-line-builtins-test/bol-scan-reads-bounded-backward-chunks ()
  "A deep BOL lookup never copies more than one bounded suffix chunk."
  (emacs-line-builtins-test--with-fresh-buffer
      (concat (make-string 10000 ?a) "\né漢\nx")
    (let ((original-substring (symbol-function 'nelisp-ec-buffer-substring))
          (max-requested 0)
          (requests 0))
      (cl-letf (((symbol-function 'nelisp-ec-buffer-substring)
                 (lambda (start end)
                   (setq requests (1+ requests)
                         max-requested
                         (max max-requested (- end start)))
                   (funcall original-substring start end))))
        ;; At the second newline, multibyte characters still count as one
        ;; buffer position each, and the preceding newline sets this BOL.
        (should (= 10002 (emacs-line--bol-pos 10004)))
        (should (<= max-requested emacs-line--bol-scan-chunk-size))
        (should (= requests 1))
        ;; A long line with no newline walks back in bounded pieces to bob.
        (setq requests 0 max-requested 0)
        (should (= 1 (emacs-line--bol-pos 10001)))
        (should (> requests 1))
        (should (<= max-requested emacs-line--bol-scan-chunk-size))))))

(ert-deftest emacs-line-builtins-test/eol-scan-reads-bounded-forward-chunks ()
  "A long EOL lookup copies only bounded forward chunks."
  (emacs-line-builtins-test--with-fresh-buffer
      (concat "é漢" (make-string 10000 ?a) "\nend")
    (let ((original-substring (symbol-function 'nelisp-ec-buffer-substring))
          (max-requested 0)
          (requests 0))
      (cl-letf (((symbol-function 'nelisp-ec-buffer-substring)
                 (lambda (start end)
                   (setq requests (1+ requests)
                         max-requested
                         (max max-requested (- end start)))
                   (funcall original-substring start end))))
        (should (= 10003 (emacs-line--eol-pos 1)))
        (should (> requests 1))
        (should (<= max-requested emacs-line--bol-scan-chunk-size))))))

(ert-deftest emacs-line-builtins-test/vertical-motion-walks-only-nearby-lines ()
  "No-wrap vertical motion is local, bounded, and respects narrowing."
  (with-temp-buffer
    (insert (apply #'concat (make-list 4000 "x\n")))
    (goto-char (point-max))
    (let ((original-before (symbol-function 'char-before))
          (original-after (symbol-function 'char-after))
          (char-reads 0))
      (cl-letf (((symbol-function 'char-before)
                 (lambda (&optional position)
                   (setq char-reads (1+ char-reads))
                   (funcall original-before position)))
                ((symbol-function 'char-after)
                 (lambda (&optional position)
                   (setq char-reads (1+ char-reads))
                   (funcall original-after position)))
                ((symbol-function 'buffer-substring-no-properties)
                 (lambda (&rest _args)
                   (error "vertical motion must not copy the buffer"))))
        (should (= -1 (emacs-cc-indent-1--vertical-motion -1)))
        (should (= (- (point-max) 2) (point)))
        (should (< char-reads 20))))
    (erase-buffer)
    (insert "first\né漢\nlast\n")
    (goto-char 7)
    (should (= 1 (emacs-cc-indent-1--vertical-motion 1)))
    (should (= 10 (point)))
    (should (= -1 (emacs-cc-indent-1--vertical-motion -1)))
    (should (= 7 (point)))
    (save-restriction
      (narrow-to-region 7 (point-max))
      (goto-char (point-max))
      (should (= -1 (emacs-cc-indent-1--vertical-motion -1)))
      (should (= 10 (point)))
      (should (= -1 (emacs-cc-indent-1--vertical-motion -1)))
      (should (= (point-min) (point)))
      (should (= 0 (emacs-cc-indent-1--vertical-motion -1))))))

(ert-deftest emacs-line-builtins-test/vertical-motion-clamps-at-bounds ()
  "No-wrap vertical motion returns only the lines actually traversed."
  (with-temp-buffer
    (insert "a\nb")
    (goto-char (point-min))
    (should (= 0 (emacs-cc-indent-1--vertical-motion -2)))
    (should (= 1 (emacs-cc-indent-1--vertical-motion 4)))
    (should (= (point-max) (point)))))

(ert-deftest emacs-line-builtins-test/vertical-motion-preserves-optional-column ()
  "Display-path column hints select the corresponding character column."
  (with-temp-buffer
    (insert "abc\nxyz")
    (goto-char 5)
    (let ((noninteractive nil))
      (should (= -1 (emacs-cc-indent-1--vertical-motion (cons 2 -1))))
      (should (= 3 (point))))))

(ert-deftest emacs-line-builtins-test/gui-motion-honors-invisible-line-policy ()
  "GUI line motion uses the visible-line walker when invisibility is requested."
  (with-temp-buffer
    (insert "first\nsecond\n")
    (let ((line-move-ignore-invisible t)
          (line-move-visual t)
          (noninteractive nil)
          (goal-column nil)
          (emacs-edit--line-goal-column nil)
          (visible-calls 0)
          (matrix-calls 0))
      (cl-letf (((symbol-function 'nelisp-gui-frontend--paint)
                 (lambda (&rest _args) nil))
                ((symbol-function 'emacs-redisplay--standard-buffer-p)
                 (lambda (_buffer) t))
                ((symbol-function 'emacs-redisplay--point-hidden-p)
                 (lambda (&rest _args) nil))
                ((symbol-function 'emacs-redisplay--move-by-visible-lines)
                 (lambda (_buffer _position count)
                   (setq visible-calls (1+ visible-calls))
                   (if (> count 0) 7 1)))
                ((symbol-function 'emacs-redisplay-move-point-vertically)
                 (lambda (&rest _args)
                   (setq matrix-calls (1+ matrix-calls))
                   1)))
        (goto-char (point-min))
        (emacs-edit-next-line 1)
        (should (= (point) 7))
        (emacs-edit-next-line -1)
        (should (= (point) 1))
        (should (= visible-calls 2))
        (should (= matrix-calls 0))))))

(ert-deftest emacs-line-builtins-test/gui-previous-line-keeps-goal-before-folded-run ()
  "A GUI backward line move skips a folded run and restores its goal column."
  (with-temp-buffer
    (insert "* previous heading\nhidden body\n* current heading\n")
    (let* ((previous (point-min))
           (hidden (save-excursion (goto-char previous) (forward-line 1) (point)))
           (current (save-excursion (goto-char hidden) (forward-line 1) (point)))
           (line-move-ignore-invisible t)
           (line-move-visual t)
           (noninteractive nil)
           (goal-column 3)
           (emacs-edit--line-goal-column nil)
           (last-command nil))
      (cl-letf (((symbol-function 'nelisp-gui-frontend--paint)
                 (lambda (&rest _args) nil))
                ((symbol-function 'emacs-redisplay--standard-buffer-p)
                 (lambda (_buffer) t))
                ((symbol-function 'emacs-redisplay--move-by-visible-lines)
                 (lambda (_buffer position count)
                   (should (= position current))
                   (should (= count -1))
                   hidden))
                ((symbol-function 'emacs-redisplay--point-hidden-p)
                 (lambda (_buffer position) (= position hidden))))
        (goto-char (+ current 3))
        (funcall (symbol-function 'emacs-edit-next-line) -1)
        (should (= (point) (+ previous 3)))))))

(ert-deftest emacs-line-builtins-test/vertical-motion-skips-folded-runs-and-keeps-columns ()
  "Folded logical lines do not become vertical-motion destinations."
  (with-temp-buffer
    (insert "* first heading\nvisible one\nhidden one\nhidden two\n* next heading\nvisible two\n")
    (setq-local buffer-invisibility-spec '(outline))
    (setq-local line-move-ignore-invisible t)
    (let* ((hidden-start (save-excursion
                           (goto-char (point-min))
                           (search-forward "hidden one")
                           (line-beginning-position)))
           (hidden-end (save-excursion
                         (goto-char hidden-start)
                         (forward-line 2)
                         (point)))
           (overlay (make-overlay hidden-start hidden-end))
           (cases '(("visible one" 1 "* next heading")
                    ("* next heading" -1 "visible one")
                    ("* next heading" 1 "visible two")
                    ("visible two" -1 "* next heading"))))
      (overlay-put overlay 'invisible 'outline)
      (unwind-protect
          (let ((noninteractive nil))
            (dolist (visual '(nil t))
              (let ((line-move-visual visual))
                (dolist (column '(0 3 6 nil))
                  (dolist (case cases)
                    (let* ((start-text (nth 0 case))
                           (direction (nth 1 case))
                           (target-text (nth 2 case))
                           (start (save-excursion
                                    (goto-char (point-min))
                                    (search-forward start-text)
                                    (line-beginning-position)))
                           (target (save-excursion
                                     (goto-char (point-min))
                                     (search-forward target-text)
                                     (line-beginning-position)))
                           (goal (or column 0)))
                      (goto-char (+ start (min goal
                                               (save-excursion
                                                 (goto-char start)
                                                 (- (line-end-position) start)))))
                      (should (= direction
                                 (emacs-cc-indent-1--vertical-motion
                                  (cons goal direction))))
                      (should (= (+ target (min goal
                                                (save-excursion
                                                  (goto-char target)
                                                  (- (line-end-position) target))))
                                 (point)))))))))
        (delete-overlay overlay)))))

;;;; C. Polyfill body bobp / eobp via lambda (= bypasses host shadow)

(ert-deftest emacs-line-builtins-test/polyfill-bobp-eobp-on-substrate ()
  (emacs-line-builtins-test--with-fresh-buffer "alpha\nbeta"
    (nelisp-ec-goto-char (nelisp-ec-point-min))
    (should (funcall emacs-line-builtins-test--bobp))
    (should-not (funcall emacs-line-builtins-test--eobp))
    (nelisp-ec-goto-char (nelisp-ec-point-max))
    (should-not (funcall emacs-line-builtins-test--bobp))
    (should (funcall emacs-line-builtins-test--eobp))
    (nelisp-ec-goto-char 5)
    (should-not (funcall emacs-line-builtins-test--bobp))
    (should-not (funcall emacs-line-builtins-test--eobp))))

;;;; D. Polyfill body bolp / eolp via lambda

(ert-deftest emacs-line-builtins-test/polyfill-bolp-eolp-on-substrate ()
  (emacs-line-builtins-test--with-fresh-buffer "ab\ncd"
    (nelisp-ec-goto-char 1) ; before 'a'
    (should (funcall emacs-line-builtins-test--bolp))
    (should-not (funcall emacs-line-builtins-test--eolp))
    (nelisp-ec-goto-char 3) ; before '\n'
    (should-not (funcall emacs-line-builtins-test--bolp))
    (should (funcall emacs-line-builtins-test--eolp))
    (nelisp-ec-goto-char 4) ; before 'c' (= after \n)
    (should (funcall emacs-line-builtins-test--bolp))
    (should-not (funcall emacs-line-builtins-test--eolp))
    (nelisp-ec-goto-char 6) ; eob
    (should-not (funcall emacs-line-builtins-test--bolp))
    (should (funcall emacs-line-builtins-test--eolp))))

;;;; E. line-beginning-position / line-end-position via emacs-line-- helpers

(ert-deftest emacs-line-builtins-test/line-pos-via-helpers-no-N ()
  (emacs-line-builtins-test--with-fresh-buffer "alpha\nbeta\ngamma"
    (nelisp-ec-goto-char 8) ; in "beta"
    (should (= 7 (emacs-line--bol-pos)))
    (should (= 11 (emacs-line--eol-pos)))
    ;; Helpers don't move point.
    (should (= 8 (nelisp-ec-point)))))

;;;; F. Synthetic forward-line behaviour

(ert-deftest emacs-line-builtins-test/synthetic-forward-line-positive ()
  (emacs-line-builtins-test--with-fresh-buffer "a\nb\nc\nd"
    (nelisp-ec-goto-char (nelisp-ec-point-min))
    (let ((fwd-impl
           (lambda (n)
             (let ((c n) (done nil))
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
               c))))
      (should (= 0 (funcall fwd-impl 1)))
      (should (= 3 (nelisp-ec-point))) ; start of "b"
      (should (= 0 (funcall fwd-impl 2)))
      (should (= 7 (nelisp-ec-point))) ; start of "d"
      ;; From "d" (line 4) requesting 5 forward: only 1 advance possible
      ;; (= move to EOB), so 4 remain.
      (should (= 4 (funcall fwd-impl 5)))
      (should (= 8 (nelisp-ec-point))))))

(ert-deftest emacs-line-builtins-test/direct-line-motion-preserves-column ()
  (emacs-line-builtins-test--with-fresh-buffer "abcDEF\n12\n34"
    (nelisp-ec-goto-char 11)
    (should (= 0 (emacs-line-forward-line-direct -1)))
    (should (= 8 (nelisp-ec-point)))
    (should (= 11 (emacs-line-next-line-direct 1)))
    (should (= 8 (emacs-line-previous-line-direct 1)))))

(ert-deftest emacs-line-builtins-test/synthetic-line-number-at-pos ()
  (emacs-line-builtins-test--with-fresh-buffer "alpha\nbeta\ngamma\ndelta"
    (let ((line-num
           (lambda (p)
             (let* ((bm (nelisp-ec-point-min))
                    (s (nelisp-ec-buffer-substring bm p))
                    (n (length s))
                    (i 0)
                    (count 1))
               (while (< i n)
                 (when (eq (aref s i) ?\n)
                   (setq count (+ count 1)))
                 (setq i (+ i 1)))
               count))))
      (should (= 1 (funcall line-num 1)))
      (should (= 1 (funcall line-num 5)))
      (should (= 2 (funcall line-num 7)))
      (should (= 3 (funcall line-num 13)))
      (should (= 4 (funcall line-num 18))))))

;;;; G. Helper out-of-range behaviour

(ert-deftest emacs-line-builtins-test/helpers-clamp-at-buffer-bounds ()
  (emacs-line-builtins-test--with-fresh-buffer "x"
    (should (= 1 (emacs-line--bol-pos 1)))
    (should (= 2 (emacs-line--eol-pos 1)))
    (should (= 1 (emacs-line--bol-pos 0)))   ; below point-min clamps
    (should (= 2 (emacs-line--eol-pos 5))))) ; beyond point-max clamps

;;;; H. Empty buffer

(ert-deftest emacs-line-builtins-test/helpers-empty-buffer ()
  (emacs-line-builtins-test--with-fresh-buffer ""
    (should (= 1 (emacs-line--bol-pos)))
    (should (= 1 (emacs-line--eol-pos)))))

;;;; I. Idempotence

(ert-deftest emacs-line-builtins-test/require-is-idempotent ()
  (let ((before-bol (symbol-function 'emacs-line--bol-pos))
        (before-eol (symbol-function 'emacs-line--eol-pos))
        (before-forward-line (symbol-function 'forward-line))
        (before-next-line (symbol-function 'next-line)))
    (require 'emacs-line-builtins)
    (should (eq before-bol (symbol-function 'emacs-line--bol-pos)))
    (should (eq before-eol (symbol-function 'emacs-line--eol-pos)))
    (should (eq before-forward-line (symbol-function 'forward-line)))
    (should (eq before-next-line (symbol-function 'next-line)))))

(ert-deftest emacs-line-builtins-test/bridge-overwrites-standalone-stubs-in-source ()
  (should (fboundp 'emacs-line-builtins--install-function-p))
  (should-not (emacs-line-builtins--install-function-p 'forward-line))
  (let* ((file (locate-library "emacs-line-builtins"))
         (file (if (and file (string-match-p "\\.elc\\'" file))
                   (concat (substring file 0 (- (length file) 1)))
                 file)))
    (should (and file (file-exists-p file)))
    (with-temp-buffer
      (insert-file-contents file)
      (dolist (sym '(bobp eobp bolp eolp line-beginning-position
                     line-end-position beginning-of-line end-of-line
                     forward-line line-number-at-pos next-line
                     previous-line))
        (goto-char (point-min))
        (should (search-forward
                 (format "(when (emacs-line-builtins--install-function-p '%s)"
                         sym)
                 nil t))))))

;;;; J. Doc 51 Track X audit — every keymap-bound cmd has interactive form

(defun emacs-line-builtins-test--read-defun (file marker)
  "Return the source of the form starting at MARKER (a regexp) in FILE."
  (with-temp-buffer
    (insert-file-contents file)
    (goto-char (point-min))
    (when (re-search-forward marker nil t)
      (let* ((form-start (match-beginning 0))
             (form-end (save-excursion
                         (goto-char form-start)
                         (forward-sexp)
                         (point))))
        (buffer-substring form-start form-end)))))

(ert-deftest emacs-line-builtins-test/keymap-bound-cmd-shape-audit ()
  "Doc 51 Track X (2026-05-04) audit: motion commands bound in
`nemacs-main-keymap' (= beginning-of-line / end-of-line / next-line /
previous-line) must carry `(interactive \"p\")' so prefix-arg flows
through and `call-interactively' produces a well-formed arg list.

Without the form, dispatch builds 0 args; the polyfills already accept
all-optional arglists so a no-arg call works, but the prefix-arg path
silently drops arguments, breaking `C-u 4 C-n' style motion."
  (let* ((file (locate-library "emacs-line-builtins"))
         (file (if (and file (string-match-p "\\.elc\\'" file))
                   (concat (substring file 0 (- (length file) 1)))
                 file)))
    (should (and file (file-exists-p file)))
    (dolist (spec '(("(when (emacs-line-builtins--install-function-p 'beginning-of-line)"
                     "beginning-of-line (&optional n)" "p")
                    ("(when (emacs-line-builtins--install-function-p 'end-of-line)"
                     "end-of-line (&optional n)" "p")
                    ("(when (emacs-line-builtins--install-function-p 'next-line)"
                     "next-line (&optional n _try-vscroll)" "p")
                    ("(when (emacs-line-builtins--install-function-p 'previous-line)"
                     "previous-line (&optional n _try-vscroll)" "p")))
      (let ((s (emacs-line-builtins-test--read-defun file (nth 0 spec))))
        (should s)
        (should (string-match-p (regexp-quote (nth 1 spec)) s))
        (should (string-match-p
                 (concat "(interactive \"" (nth 2 spec) "\")") s))))))

(provide 'emacs-line-builtins-test)

;;; emacs-line-builtins-test.el ends here
