;;; emacs-redisplay-display-line-numbers-test.el --- line-number glyph tests -*- lexical-binding: t; -*-

(require 'ert)
(require 'cl-lib)
(require 'emacs-buffer)
(require 'emacs-window)
(require 'emacs-frame)
(require 'emacs-tui-backend)
(require 'emacs-redisplay)
(require 'emacs-faces-builtins)

(defmacro emacs-redisplay-test--with-fresh-world (&rest body)
  "Run BODY with a clean emacs-window + nelisp-ec state."
  (declare (indent 0) (debug (body)))
  `(let ((nelisp-ec--buffers nil)
         (nelisp-ec--current-buffer nil)
         (emacs-window--id-counter 0)
         (emacs-window--root nil)
         (emacs-window--selected nil))
     ,@body))

;;; R52 display-line-numbers redisplay parity

(ert-deftest emacs-redisplay-test-dln/plain-fingerprint-skips-number-options-until-enabled ()
  (emacs-redisplay-test--with-fresh-world
    (let* ((window (emacs-window-selected-window))
           (buffer (generate-new-buffer " *dln-fingerprint-gating*"))
           (number-options '(display-line-numbers display-line-numbers-width
                             display-line-numbers-widen
                             display-line-numbers-current-absolute
                             display-line-numbers-offset
                             display-line-numbers-major-tick
                             display-line-numbers-minor-tick))
           (seen nil)
           (original (symbol-function 'emacs-redisplay--ml-local)))
      (unwind-protect
          (progn
            (with-current-buffer buffer
              (insert "plain buffer\n")
              (setq-local display-line-numbers nil))
            (emacs-window-set-window-buffer window buffer)
            (cl-letf (((symbol-function 'emacs-redisplay--ml-local)
                       (lambda (symbol &rest args)
                         (when (memq symbol number-options)
                           (push symbol seen))
                         (apply original symbol args))))
              (emacs-redisplay--snapshot-fingerprint window buffer 80 24 t)
              (should (= 1 (cl-count 'display-line-numbers seen)))
              (dolist (symbol (cdr number-options))
                (should-not (memq symbol seen)))
              ;; Negative control: enabled numbers make each relevant option
              ;; part of the window fingerprint.
              (setq seen nil)
              (with-current-buffer buffer
                (setq-local display-line-numbers 'relative))
              (emacs-redisplay--snapshot-fingerprint window buffer 80 24 t)
              (dolist (symbol number-options)
                (should (= 1 (cl-count symbol seen))))))
        (kill-buffer buffer)))))

(defun emacs-redisplay-test-dln--entries (rows)
  "Make minimal display entries from ROWS.
Each row is (START END CONTINUATION TRUNCATED)."
  (mapcar
   (lambda (spec)
     (let ((start (nth 0 spec)))
       (list (vector (emacs-redisplay--make-glyph :char ?x :buf-pos start))
             start (nth 1 spec) (nth 2 spec) nil nil nil nil (nth 3 spec))))
   rows))

(defun emacs-redisplay-test-dln--numbered (rows point width)
  "Return (MARGIN . NUMBERED-ROWS) for ROWS at POINT in current buffer."
  (let ((margin (emacs-redisplay--line-number-columns (current-buffer))))
    (cons margin
          (emacs-redisplay--numbered-rows
           (emacs-redisplay-test-dln--entries rows)
           (current-buffer) width margin point))))

(defun emacs-redisplay-test-dln--prefix (entry columns)
  "Return the line-number prefix text from ENTRY's first COLUMNS glyphs."
  (let ((vec (car entry)))
    (apply #'string
           (cl-loop for i below columns
                    collect (let ((glyph (and (< i (length vec)) (aref vec i))))
                              (if glyph (emacs-redisplay-glyph-char glyph) ?\s))))))

(defun emacs-redisplay-test-dln--label (entry columns)
  "Return ENTRY's trimmed line-number label."
  (replace-regexp-in-string "\\` +\\| +\\'" ""
                            (emacs-redisplay-test-dln--prefix entry columns)))

(defun emacs-redisplay-test-dln--row-face (entry)
  "Return the face on ENTRY's first line-number cell."
  (let ((glyph (and (> (length (car entry)) 0) (aref (car entry) 0))))
    (and glyph (emacs-redisplay-glyph-face glyph))))

(ert-deftest emacs-redisplay-test-dln/nearby-row-lines-increment-and-large-gaps-fall-back ()
  (with-temp-buffer
    (insert "one\ntwo\nthree\n")
    (should (= 2 (emacs-redisplay--line-number-after
                  (current-buffer) 1 1 5 nil)))
    (should (= 2 (emacs-redisplay--line-number-after
                  (current-buffer) 5 2 5 nil)))
    ;; Negative control: a large folded gap must use the indexed line lookup.
    (let ((lookups 0))
      (cl-letf (((symbol-function 'emacs-redisplay--line-number-at)
                 (lambda (_buffer _position _widen)
                   (setq lookups (1+ lookups)) 77)))
        (should (= 77 (emacs-redisplay--line-number-after
                       (current-buffer) 1 1 300 nil)))
        (should (= 1 lookups))))))

(ert-deftest emacs-redisplay-test-dln/cursor-line-comparison-uses-cached-line-counter ()
  (with-temp-buffer
    (insert "aa\nbb\ncc\n")
    (let ((buffer (current-buffer))
          (old-point 1)
          (new-point 4))
      ;; Seed the cursor cache before forbidding the direct line scanner.
      (let ((emacs-redisplay--ml-point-override old-point))
        (emacs-redisplay--ml-line buffer))
      (cl-letf (((symbol-function 'line-number-at-pos)
                 (lambda (&rest _args)
                   (error "cursor comparison used line-number-at-pos"))))
        ;; Negative control: same column on the next logical line must differ.
        (should-not (emacs-redisplay--point-line-column-equal-p
                     buffer old-point new-point))))))

(ert-deftest emacs-redisplay-test-dln/visible-row-faces-realize-once-per-face ()
  (with-temp-buffer
    (insert "a\nb\nc\nd")
    (setq-local display-line-numbers t)
    (let* ((rows (emacs-redisplay-test-dln--entries
                  '((1 3 nil nil) (3 5 nil nil) (5 7 nil nil) (7 8 nil nil))))
           (calls nil)
           (realize (symbol-function 'emacs-redisplay-realize-face)))
      (cl-letf (((symbol-function 'emacs-redisplay-realize-face)
                 (lambda (face)
                   (push face calls)
                   (funcall realize face))))
        (emacs-redisplay--numbered-rows
         rows (current-buffer) 24
         (emacs-redisplay--line-number-columns (current-buffer)) 3))
      (should (= 2 (length calls)))
      (should (= 1 (cl-count 'line-number calls)))
      (should (= 1 (cl-count 'line-number-current-line calls)))))
  ;; Negative control: a major-tick face remains a separately realized face.
  (with-temp-buffer
    (insert "a\nb\nc")
    (setq-local display-line-numbers t display-line-numbers-major-tick 2)
    (let ((calls nil)
          (realize (symbol-function 'emacs-redisplay-realize-face)))
      (cl-letf (((symbol-function 'emacs-redisplay-realize-face)
                 (lambda (face)
                   (push face calls)
                   (funcall realize face))))
        (emacs-redisplay--numbered-rows
         (emacs-redisplay-test-dln--entries
          '((1 3 nil nil) (3 5 nil nil) (5 6 nil nil)))
         (current-buffer) 24
         (emacs-redisplay--line-number-columns (current-buffer)) 1))
      (should (member 'line-number-major-tick calls))
      (should (= (length calls) (length (delete-dups calls)))))))

(ert-deftest emacs-redisplay-test-dln/absolute-relative-and-current-face-match-line-number-at-pos ()
  (with-temp-buffer
    (insert "a\nb\nc\nd\ne\n")
    (setq-local display-line-numbers 'relative)
    (setq-local display-line-numbers-current-absolute nil)
    (let* ((positions '(1 3 5 7 9))
           (rows (mapcar (lambda (position) (list position (1+ position) nil nil)) positions))
           (point 5)
           (numbered (emacs-redisplay-test-dln--numbered rows point 24))
           (margin (car numbered))
           (entries (cdr numbered))
           (current (line-number-at-pos point)))
      (should (= 4 margin))
      (should (equal '("2" "1" "0" "1" "2")
                     (mapcar (lambda (entry)
                               (emacs-redisplay-test-dln--label entry margin)) entries)))
      (should (eq 'line-number-current-line
                  (emacs-redisplay-test-dln--row-face (nth 2 entries))))
      (should (eq 'line-number
                  (emacs-redisplay-test-dln--row-face (car entries))))
      (should (= ?x (emacs-redisplay-glyph-char
                     (aref (car (nth 2 entries)) margin))))
      (setq-local display-line-numbers t)
      (let* ((absolute (emacs-redisplay-test-dln--numbered rows point 24))
             (columns (car absolute))
             (absolute-rows (cdr absolute)))
        (should (equal (mapcar (lambda (position)
                                (number-to-string (line-number-at-pos position))) positions)
                       (mapcar (lambda (entry)
                                 (emacs-redisplay-test-dln--label entry columns))
                               absolute-rows)))))))

(ert-deftest emacs-redisplay-test-dln/visual-relative-counts-wrapped-rows-but-labels-continuations-blank ()
  (with-temp-buffer
    (insert "abcde\nx\ny")
    (setq-local display-line-numbers 'visual)
    (setq-local display-line-numbers-current-absolute nil)
    (let* ((rows '((1 4 nil t) (4 7 t nil) (7 9 nil nil) (9 10 nil nil)))
           (point 10)
           (numbered (emacs-redisplay-test-dln--numbered rows point 24))
           (margin (car numbered))
           (entries (cdr numbered)))
      (should (equal '("3" "" "1" "0")
                     (mapcar (lambda (entry)
                               (emacs-redisplay-test-dln--label entry margin)) entries)))
      (should (= 4 margin))
      (should (= ?x (emacs-redisplay-glyph-char (aref (car (nth 0 entries)) margin))))
      (should (= ?x (emacs-redisplay-glyph-char (aref (car (nth 1 entries)) margin)))))))

(ert-deftest emacs-redisplay-test-dln/final-newline-eob-row-is-blank-but-middle-empty-line-is-numbered ()
  (with-temp-buffer
    (insert "one\n\ntwo\n")
    (setq-local display-line-numbers t)
    (let* ((positions '((1 5 nil nil) (5 6 nil nil)
                        (6 10 nil nil) (10 10 nil nil)))
           (numbered (emacs-redisplay-test-dln--numbered positions 1 24))
           (columns (car numbered))
           (labels (mapcar (lambda (entry)
                             (emacs-redisplay-test-dln--label entry columns))
                           (cdr numbered))))
      (should (= 4 (line-number-at-pos (point-max))))
      (should (equal '("1" "2" "3" "") labels))
      ;; Negative control: ordinary blank lines keep their GNU logical number;
      ;; only the empty row after the final newline at true EOB is suppressed.
      (should (= 2 (line-number-at-pos 5)))
      (should (equal "2" (nth 1 labels))))))

(ert-deftest emacs-redisplay-test-dln/narrowing-widen-and-offset-use-gnu-line-bases ()
  (with-temp-buffer
    (insert "one\ntwo\nthree\nfour\nfive")
    (let* ((positions '(9 15))
           (rows (mapcar (lambda (position) (list position (+ position 3) nil nil)) positions)))
      (narrow-to-region 9 19)
      (setq-local display-line-numbers t)
      (let* ((local (emacs-redisplay-test-dln--numbered rows 9 24))
             (margin (car local)))
        (should (equal '("1" "2")
                       (mapcar (lambda (entry)
                                 (emacs-redisplay-test-dln--label entry margin))
                               (cdr local))))
        (setq-local display-line-numbers-widen t)
        (let ((widened (emacs-redisplay-test-dln--numbered rows 9 24)))
          (should (equal '("3" "4")
                         (mapcar (lambda (entry)
                                   (emacs-redisplay-test-dln--label entry (car widened)))
                                 (cdr widened)))))
        (setq-local display-line-numbers-widen nil)
        (setq-local display-line-numbers-offset 5)
        (let ((offset (emacs-redisplay-test-dln--numbered rows 9 24)))
          (should (equal '("8" "9")
                         (mapcar (lambda (entry)
                                   (emacs-redisplay-test-dln--label entry (car offset)))
                                 (cdr offset)))))
        ;; GNU ignores the offset in relative mode and numbers from the local
        ;; narrowing unless `display-line-numbers-widen' is set explicitly.
        (setq-local display-line-numbers 'relative)
        (let ((relative (emacs-redisplay-test-dln--numbered rows 9 24)))
          (should (equal '("1" "1")
                         (mapcar (lambda (entry)
                                   (emacs-redisplay-test-dln--label entry (car relative)))
                                 (cdr relative)))))))))

(ert-deftest emacs-redisplay-test-dln/ticks-disable-property-and-current-face-precedence ()
  (with-temp-buffer
    (insert "one\ntwo\nthree\nfour\nfive\nsix")
    (setq-local display-line-numbers t)
    (setq-local display-line-numbers-major-tick 3)
    (setq-local display-line-numbers-minor-tick 2)
    (put-text-property 9 10 'display-line-numbers-disable t)
    (let* ((positions '(1 5 9 15 20 25))
           (rows (mapcar (lambda (position) (list position (+ position 1) nil nil)) positions))
           (numbered (emacs-redisplay-test-dln--numbered rows 1 24))
           (margin (car numbered))
           (entries (cdr numbered)))
      (should (eq 'line-number-current-line
                  (emacs-redisplay-test-dln--row-face (nth 0 entries))))
      (should (eq 'line-number-minor-tick
                  (emacs-redisplay-test-dln--row-face (nth 1 entries))))
      (should (eq 'line-number-major-tick
                  (emacs-redisplay-test-dln--row-face (nth 2 entries))))
      (should (equal "" (emacs-redisplay-test-dln--label (nth 2 entries) margin)))
      (should (eq 'line-number-minor-tick
                  (emacs-redisplay-test-dln--row-face (nth 3 entries))))
      (should (eq 'line-number-major-tick
                  (emacs-redisplay-test-dln--row-face (nth 5 entries)))))))

(ert-deftest emacs-redisplay-test-dln/folded-invisible-lines-keep-logical-numbers ()
  (with-temp-buffer
    (insert "heading\nfolded text\nnext heading\n")
    (setq-local display-line-numbers t)
    (setq-local buffer-invisibility-spec '(dln-fold))
    (put-text-property 9 21 'invisible 'dln-fold)
    (let* ((window (emacs-window-selected-window))
           (end (point-max))
           (visible (buffer-substring (point-min) end))
           (entries (emacs-redisplay--source-entries
                     window visible (point-min) end 30 (current-buffer) nil))
           (numbered (emacs-redisplay--numbered-rows
                      entries (current-buffer) 30
                      (emacs-redisplay--line-number-columns (current-buffer)) 1)))
      ;; The hidden newline joins the next visible heading to the same display
      ;; row; its label follows the first visible source glyph (logical line 3).
      (should (= 3 (length numbered)))
      (should (equal '("1" "3" "")
                     (mapcar (lambda (entry)
                               (emacs-redisplay-test-dln--label
                                entry (emacs-redisplay--line-number-columns
                                       (current-buffer))))
                             numbered))))))

(ert-deftest emacs-redisplay-test-dln/column-width-grows-at-hundred-and-respects-minimum ()
  (with-temp-buffer
    (setq-local display-line-numbers t)
    (dotimes (_ 98) (insert "x\n"))
    (insert "x")
    (should (= 4 (emacs-redisplay--line-number-columns (current-buffer))))
    (insert "\nx")
    (should (= 5 (emacs-redisplay--line-number-columns (current-buffer))))
    (setq-local display-line-numbers-width 6)
    (should (= 8 (emacs-redisplay--line-number-columns (current-buffer))))))


(ert-deftest emacs-redisplay-test-dln/nil-and-mode-type-select-number-mode ()
  (with-temp-buffer
    (insert "one\ntwo\n")
    (setq-local display-line-numbers nil)
    (should (= 0 (emacs-redisplay--line-number-columns (current-buffer))))
    (setq-local display-line-numbers-type 'relative)
    (emacs-redisplay-display-line-numbers-mode 1)
    (should (eq 'relative display-line-numbers))
    (should (= 4 (emacs-redisplay--line-number-columns (current-buffer))))
    (emacs-redisplay-display-line-numbers-mode -1)
    (should-not display-line-numbers)))

(ert-deftest emacs-redisplay-test-dln/relative-cursor-refresh-stays-cursor-and-dirties-only-number-gutters ()
  (emacs-redisplay-test--with-fresh-world
    (let* ((handle (emacs-redisplay-init))
           (window (emacs-window-selected-window))
           (buffer (generate-new-buffer " *dln-relative-cursor*"))
           (branches nil)
           (source-row-texts
            (lambda (rows)
              (cl-loop for row across rows
                       when (numberp (emacs-redisplay-glyph-row-start-pos row))
                       collect
                       (substring (emacs-redisplay-glyph-row-text row)
                                  (emacs-redisplay-glyph-row-number-columns row))))))
      (unwind-protect
          (progn
            (with-current-buffer buffer
              (insert "one\ntwo\nthree\nfour\nfive\nsix\nseven\neight\n")
              (setq-local display-line-numbers 'relative)
              (setq-local display-line-numbers-current-absolute nil))
            (emacs-window-set-window-buffer window buffer)
            (emacs-window-set-window-point window 1)
            (let* ((before (emacs-redisplay-redisplay-window handle window))
                   (before-rows (emacs-redisplay-glyph-matrix-rows before))
                   (body (funcall source-row-texts before-rows))
                   (mode-line-before
                    (cl-loop for row in (append before-rows nil)
                             for text = (emacs-redisplay-glyph-row-text row)
                             when (string-match-p "All L[0-9]+" text)
                             return text)))
              (with-current-buffer buffer (goto-char (point-max)))
              (emacs-window-set-window-point window (with-current-buffer buffer (point)))
              (let ((emacs-redisplay-window-branch-hook
                     (list (lambda (_window branch) (push branch branches)))))
                (let* ((after (emacs-redisplay-redisplay-window handle window))
                       (after-rows (emacs-redisplay-glyph-matrix-rows after))
                       (after-body (funcall source-row-texts after-rows))
                       (mode-line-after
                        (cl-loop for row in (append after-rows nil)
                                 for text = (emacs-redisplay-glyph-row-text row)
                                 when (string-match-p "All L[0-9]+" text)
                                 return text))
                       (dirty (emacs-redisplay-glyph-matrix-dirty-set after)))
                  (should (equal '(cursor) branches))
                  (should (equal body after-body))
                  ;; The point-sensitive mode-line row is outside the source
                  ;; body and must show the newly selected line.
                  (should (string-match-p "All L1" mode-line-before))
                  (should (string-match-p "All L9" mode-line-after))
                  (should (cl-some (lambda (row)
                                     (emacs-redisplay-glyph-row-number-only-dirty-p row))
                                   (append after-rows nil)))
                  (should (cl-some #'identity (append dirty nil)))))))
        (when (buffer-live-p buffer) (kill-buffer buffer))
        (emacs-redisplay-shutdown handle)))))

(ert-deftest emacs-redisplay-test-dln/relative-wrapped-cursor-dirties-only-changed-gutters ()
  (emacs-redisplay-test--with-fresh-world
    (let* ((handle (emacs-redisplay-init))
           (window (emacs-window-selected-window))
           (buffer (generate-new-buffer " *dln-relative-wrapped-cursor*"))
           (branches nil)
           before after)
      (unwind-protect
          (progn
            (setf (emacs-window-total-cols window) 14
                  (emacs-window-total-lines window) 12)
            (with-current-buffer buffer
              (insert "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMN\nsecond line\nthird line\nfourth line")
              (setq-local display-line-numbers 'relative
                          display-line-numbers-current-absolute t
                          truncate-lines nil
                          mode-line-format "L%l"
                          header-line-format nil))
            (emacs-window-set-window-buffer window buffer)
            (emacs-window-set-window-point
             window (with-current-buffer buffer (point-min)))
            (let ((emacs-redisplay-truncate-lines nil)
                  (truncate-partial-width-windows nil))
              (setq before (emacs-redisplay-redisplay-window handle window)))
            (let* ((rows (emacs-redisplay-glyph-matrix-rows before))
                   (dirty (emacs-redisplay-glyph-matrix-dirty-set before))
                   (old-labels (make-vector (length rows) nil))
                   (mode-line-before
                    (emacs-redisplay-glyph-row-text
                     (aref rows (1- (length rows)))))
                   (continuations nil))
              ;; This headless fixture may reuse rows whose gutter glyphs are
              ;; present before the weak line-number metadata is attached.
              ;; Seed that metadata from the rendered prefix so the cursor-only
              ;; updater sees every visual row, including blank continuations.
              (dotimes (index (length rows))
                (let* ((row (aref rows index))
                       (position (emacs-redisplay-glyph-row-start-pos row)))
                  (when (and (integerp position)
                             (null (emacs-redisplay--line-number-row-state row)))
                    (emacs-redisplay--record-line-number-row-state
                     row 4 (emacs-redisplay--line-number-at buffer position nil)
                     position nil))
                  (when (integerp position)
                    (emacs-redisplay-glyph-row-number-label-state row))))
              (dotimes (index (length rows))
                (let* ((row (aref rows index))
                       (state (emacs-redisplay--line-number-row-state row))
                       (columns (if state (aref state 0) 4))
                       (glyphs (emacs-redisplay-glyph-row-glyphs row))
                       (text (make-string columns ?\s))
                       (face nil))
                  (dotimes (column columns)
                    (let ((glyph (aref glyphs column)))
                      (when glyph
                        (aset text column (emacs-redisplay-glyph-char glyph))
                        (unless face
                          (setq face (emacs-redisplay-glyph-face glyph))))))
                  (when (emacs-redisplay-glyph-row-continuation-p row)
                    (push index continuations))
                  (let ((position (emacs-redisplay-glyph-row-start-pos row)))
                    (when (and (integerp position) (> columns 0))
                      (aset old-labels index
                            (vector text face
                                    (emacs-redisplay-glyph-row-continuation-p row)
                                    (emacs-redisplay--line-number-at buffer position nil)
                                    position (and state (aref state 5)) columns))))))
              (unless continuations
                (message "wrapped probe: cols=%S matrix-width=%S rows=%S split=%S"
                         (emacs-window-total-cols window)
                         (emacs-redisplay-glyph-matrix-width before)
                         (mapcar (lambda (row)
                                   (list (emacs-redisplay-glyph-row-start-pos row)
                                         (emacs-redisplay-glyph-row-used row)))
                                 (append rows nil))
                         (let ((emacs-redisplay-truncate-lines nil))
                           (emacs-redisplay--split-into-visual-lines
                            "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMN"
                            (emacs-redisplay-glyph-matrix-width before)))))
              (should continuations)
              (fillarray dirty nil)
              (dotimes (index (length rows))
                (emacs-redisplay--set-line-number-row-dirty
                 (aref rows index) nil))
              (with-current-buffer buffer
                (goto-char (point-min))
                (forward-line 1))
              (emacs-window-set-window-point
               window (with-current-buffer buffer (point)))
              (let ((emacs-redisplay-truncate-lines nil)
                    (truncate-partial-width-windows nil)
                    (emacs-redisplay--cursor-number-label-only t)
                    (emacs-redisplay-window-branch-hook
                     (list (lambda (_window branch) (push branch branches)))))
                (setq after (emacs-redisplay-redisplay-window handle window)))
              (let* ((after-rows (emacs-redisplay-glyph-matrix-rows after))
                     (after-dirty (emacs-redisplay-glyph-matrix-dirty-set after))
                     (point (with-current-buffer buffer (point)))
                     (point-line 2)
                     expected actual current-row)
                (dotimes (index (length after-rows))
                  (let* ((row (aref after-rows index))
                         (old (aref old-labels index))
                         (state (emacs-redisplay--line-number-row-state row)))
                         (when (and old (> (aref old 6) 0)
                               (not (aref old 2)))
                      (let* ((line (aref old 3))
                             (position (+ (emacs-redisplay-glyph-row-start-pos row)
                                          (or (aref old 4) 0)))
                             (label-face
                              (emacs-redisplay--line-number-label-and-face
                               buffer position nil 0 nil point-line 'relative 0 nil t
                               0 0 line (aref old 5) t))
                             (label (car label-face))
                             (text (concat
                                    (make-string
                                     (max 0 (- (aref old 6) 1 (length label))) ?\s)
                                    label " ")))
                        (unless (and (equal (aref old 0) text)
                                     (eq (aref old 1) (cdr label-face)))
                          (push index expected))
                        (when (and (= line point-line)
                                   (not (emacs-redisplay-glyph-row-continuation-p row)))
                          (setq current-row (cons row label-face)))))
                    (when (aref after-dirty index) (push index actual))))
                (setq expected (nreverse expected)
                      actual (nreverse actual))
                ;; Row 11 is the mode line in this fixture.  Its `%l' value
                ;; changed from line 1 to line 2, so it is part of the dirty
                ;; set even though it is not a numbered body gutter.
                (setq expected
                      (sort (cons (1- (length after-rows)) expected) #'<))
                (should (string-match-p "L1" mode-line-before))
                (should (string-match-p
                         "L2"
                         (emacs-redisplay-glyph-row-text
                          (aref after-rows (1- (length after-rows))))))
                (should (equal '(cursor) branches))
                (should (> (length expected) 0))
                (should (equal expected actual))
                (dolist (index continuations)
                  (should-not (aref after-dirty index))
                  (should-not
                   (emacs-redisplay-glyph-row-number-only-dirty-p
                    (aref after-rows index))))
                (should current-row)
                (should (equal "2" (car (cdr current-row))))
                (should (eq 'line-number-current-line
                            (cdr (cdr current-row))))
                (should (memq (car current-row)
                              (mapcar (lambda (index) (aref after-rows index)) expected)))
                (should (<= 0 point))))
        (when (buffer-live-p buffer) (kill-buffer buffer))
        (emacs-redisplay-shutdown handle))))))

(ert-deftest emacs-redisplay-test-dln/plain-cursor-skips-number-updater-until-enabled ()
  (emacs-redisplay-test--with-fresh-world
    (let* ((handle (emacs-redisplay-init))
           (window (emacs-window-selected-window))
           (buffer (generate-new-buffer " *dln-disabled-cursor-cost*")))
      (unwind-protect
          (progn
            (with-current-buffer buffer
              (insert "one\ntwo\nthree\nfour\nfive\nsix\n")
              (setq-local display-line-numbers nil))
            (emacs-window-set-window-buffer window buffer)
            (emacs-window-set-window-point window 1)
            (emacs-redisplay-redisplay-window handle window)
            (emacs-window-set-window-point window 3)
            (let ((calls 0)
                  (original (symbol-function
                             'emacs-redisplay--refresh-cursor-only-numbered-rows)))
              (cl-letf (((symbol-function 'emacs-redisplay--refresh-cursor-only-numbered-rows)
                         (lambda (&rest args)
                           (setq calls (1+ calls))
                           (apply original args))))
                (emacs-redisplay-redisplay-window handle window))
              (should (= 0 calls)))
            ;; Negative control: enabling relative numbers must enter the same
            ;; updater on the next cursor-only refresh.
            (with-current-buffer buffer
              (setq-local display-line-numbers 'relative))
            (emacs-redisplay-redisplay-window handle window)
            (emacs-window-set-window-point window 5)
            (let ((calls 0)
                  (original (symbol-function
                             'emacs-redisplay--refresh-cursor-only-numbered-rows)))
              (cl-letf (((symbol-function 'emacs-redisplay--refresh-cursor-only-numbered-rows)
                         (lambda (&rest args)
                           (setq calls (1+ calls))
                           (apply original args))))
                (emacs-redisplay-redisplay-window handle window))
              (should (> calls 0))))
        (when (buffer-live-p buffer) (kill-buffer buffer))
        (emacs-redisplay-shutdown handle)))))

(ert-deftest emacs-redisplay-test-dln/empty-insert-tail-ignores-gutter-and-rejects-body-glyphs ()
  (let* ((gutter (emacs-redisplay--make-glyph :char ?\s :face 'line-number))
         (glyphs (make-vector 6 nil))
         (entry (list glyphs 10 10 nil nil nil nil nil nil 4)))
    (dotimes (i 4) (aset glyphs i gutter))
    (should (emacs-redisplay--visible-insert-empty-tail-p entry 10))
    ;; A `line-prefix' glyph has no source position and leaves the row empty.
    (aset glyphs 4 (emacs-redisplay--make-glyph :char ?> :synthetic t))
    (should (emacs-redisplay--visible-insert-empty-tail-p entry 10))
    ;; Negative controls: a body glyph or a nonempty source interval must no
    ;; longer be accepted as the terminal empty row.  Buffer text and overlay
    ;; strings always carry a source position.
    (aset glyphs 4 (emacs-redisplay--make-glyph :char ?x :face 'default
                                                :buf-pos 10))
    (should-not (emacs-redisplay--visible-insert-empty-tail-p entry 10))
    (aset glyphs 4 nil)
    (setf (nth 2 entry) 11)
    (should-not (emacs-redisplay--visible-insert-empty-tail-p entry 10))))

(ert-deftest emacs-redisplay-test-dln/insert-beside-wrapped-overlay-string-matches-rebuild ()
  (dolist (property '(before-string after-string))
    (dolist (advance '(nil t))
      (dolist (numbers '(nil t))
        (emacs-redisplay-test--with-fresh-world
          (let* ((handle (emacs-redisplay-init))
                 (window (emacs-window-selected-window))
                 (buffer (generate-new-buffer " *wrapped-overlay-string*"))
                 (rows (lambda (matrix)
                         (mapcar (lambda (row)
                                   (list (emacs-redisplay-glyph-row-text row)
                                         (emacs-redisplay-glyph-row-start-pos row)
                                         (emacs-redisplay-glyph-row-end-pos row)))
                                 (append (emacs-redisplay-glyph-matrix-rows matrix)
                                         nil)))))
            (unwind-protect
                (let (point)
                  (with-current-buffer buffer
                    (insert "one\n" (make-string 70 ?a))
                    (setq point (point))
                    (setq-local display-line-numbers numbers)
                    (overlay-put (make-overlay point point nil (not advance) advance)
                                 property (make-string 40 ?S)))
                  (emacs-window-set-window-buffer window buffer)
                  (emacs-window-set-window-point window point)
                  (emacs-redisplay-redisplay-window handle window)
                  (with-current-buffer buffer (insert "x"))
                  (should
                   (equal (funcall rows (emacs-redisplay-redisplay-window
                                         handle window))
                          (funcall rows (emacs-redisplay-redisplay-window
                                         (emacs-redisplay-init) window)))))
              (kill-buffer buffer))))))))

(ert-deftest emacs-redisplay-test-dln/cursor-gutter-hash-reuses-unchanged-body-hash ()
  (let* ((glyphs (make-vector 10 nil))
         (row (emacs-redisplay--make-glyph-row :glyphs glyphs :used 8)))
    (dotimes (i 3)
      (aset glyphs i
            (emacs-redisplay--make-glyph :char (if (= i 1) ?1 ?\s)
                                         :face 'line-number)))
    (dotimes (i 5)
      (aset glyphs (+ i 3)
            (emacs-redisplay--make-glyph :char (+ ?a i) :face 'default)))
    (emacs-redisplay--record-line-number-row-state row 3)
    (let* ((expected (emacs-redisplay--row-hash glyphs 8))
           (prefix (emacs-redisplay--row-hash-range glyphs 0 3)))
      (should (= expected (emacs-redisplay--line-number-row-hash row)))
      (should (= expected (emacs-redisplay--line-number-row-hash row prefix)))
      ;; Negative control: a corrupted precomputed prefix must be rejected by
      ;; comparison with the ordinary row hash.
      (should-not (= expected
                     (emacs-redisplay--line-number-row-hash row (1+ prefix)))))
    (aset glyphs 1 (emacs-redisplay--make-glyph :char ?2 :face 'line-number))
    (should (= (emacs-redisplay--row-hash glyphs 8)
               (emacs-redisplay--line-number-row-hash row)))
    ;; Negative control: a body edit invalidates the cached body component.
    (aset glyphs 4 (emacs-redisplay--make-glyph :char ?z :face 'success))
    (should-not (= (emacs-redisplay--row-hash glyphs 8)
                   (emacs-redisplay--line-number-row-hash row)))))

(ert-deftest emacs-redisplay-test-dln/plain-rows-skip-unused-number-body-hash ()
  (let* ((row (emacs-redisplay--make-glyph-row
               :glyphs (vector (emacs-redisplay--make-glyph :char ?x :face 'default))
               :used 1))
         (calls 0))
    (cl-letf (((symbol-function 'emacs-redisplay--row-hash-range)
               (lambda (&rest _args) (setq calls (1+ calls)) 123)))
      (emacs-redisplay--record-line-number-row-state row 0)
      (should (= calls 0))
      ;; Negative control: numbered rows still cache their body component.
      (emacs-redisplay--record-line-number-row-state row 1)
      (should (= calls 1))
      (should (= 123 (emacs-redisplay-glyph-row-number-body-hash row)))
      (emacs-redisplay--clear-line-number-row-state row)
      (should (= 0 (emacs-redisplay-glyph-row-number-columns row)))
      (should (= 0 (emacs-redisplay-glyph-row-number-body-hash row)))
      (should-not (emacs-redisplay-glyph-row-line-number-value row)))))

(ert-deftest emacs-redisplay-test-dln/cursor-refresh-reuses-glyph-cells-and-recreates-missing-cell ()
  (emacs-redisplay-test--with-fresh-world
    (let* ((handle (emacs-redisplay-init))
           (window (emacs-window-selected-window))
           (buffer (generate-new-buffer " *dln-glyph-reuse*")))
      (unwind-protect
          (progn
            (with-current-buffer buffer
              (insert "one\ntwo\nthree\nfour\nfive\nsix\n")
              (setq-local display-line-numbers 'relative))
            (emacs-window-set-window-buffer window buffer)
            (emacs-window-set-window-point window 1)
            (let* ((matrix (emacs-redisplay-redisplay-window handle window))
                   (rows (emacs-redisplay-glyph-matrix-rows matrix))
                   (row (aref rows 0))
                   (glyphs (emacs-redisplay-glyph-row-glyphs row))
                   (columns (emacs-redisplay-glyph-row-number-columns row))
                   (gutter (cl-loop for i below columns collect (aref glyphs i)))
                   (body (cl-loop for i from columns below
                                  (emacs-redisplay-glyph-row-used row)
                                  collect (aref glyphs i))))
              (emacs-redisplay--refresh-cursor-only-numbered-rows
               matrix buffer (with-current-buffer buffer (point-max)))
              (dotimes (i columns)
                (should (eq (nth i gutter) (aref glyphs i))))
              (cl-loop for i from columns below
                       (emacs-redisplay-glyph-row-used row)
                       for saved in body
                       do (should (eq saved (aref glyphs i))))
              ;; Negative control: an absent gutter cell must be recreated,
              ;; while the unchanged body cells retain their identities.
              (aset glyphs 0 nil)
              (emacs-redisplay--refresh-cursor-only-numbered-rows matrix buffer 1)
              (should (emacs-redisplay-glyph-p (aref glyphs 0)))
              (should-not (eq (nth 0 gutter) (aref glyphs 0)))
              (cl-loop for i from columns below
                       (emacs-redisplay-glyph-row-used row)
                       for saved in body
                       do (should (eq saved (aref glyphs i))))))
        (when (buffer-live-p buffer) (kill-buffer buffer))
        (emacs-redisplay-shutdown handle)))))

(ert-deftest emacs-redisplay-test-dln/cursor-refresh-uses-cached-disable-property ()
  (emacs-redisplay-test--with-fresh-world
    (let* ((handle (emacs-redisplay-init))
           (window (emacs-window-selected-window))
           (buffer (generate-new-buffer " *dln-disable-cache*")))
      (unwind-protect
          (progn
            (with-current-buffer buffer
              (insert "one\ntwo\nthree\nfour\nfive\nsix\n")
              (setq-local display-line-numbers 'relative))
            (emacs-window-set-window-buffer window buffer)
            (emacs-window-set-window-point window 1)
            (let* ((first (emacs-redisplay-redisplay-window handle window))
                   (row (aref (emacs-redisplay-glyph-matrix-rows first) 0))
                   (columns (emacs-redisplay-glyph-row-number-columns row)))
              (should-not (emacs-redisplay-glyph-row-line-number-disabled-p row))
              (with-current-buffer buffer
                (put-text-property 1 2 'display-line-numbers-disable t))
              (let* ((disabled-matrix (emacs-redisplay-redisplay-window handle window))
                     (disabled-row
                      (aref (emacs-redisplay-glyph-matrix-rows disabled-matrix) 0)))
                (should (emacs-redisplay-glyph-row-line-number-disabled-p disabled-row))
                (should (equal "" (emacs-redisplay-test-dln--label
                                    (list (emacs-redisplay-glyph-row-glyphs disabled-row))
                                    columns)))
                ;; Cursor refresh must consume the row cache without querying
                ;; text properties again.
                (cl-letf (((symbol-function 'emacs-redisplay--line-number-disabled-p)
                           (lambda (&rest _) (error "disable property re-read"))))
                  (emacs-redisplay--refresh-cursor-only-numbered-rows
                   disabled-matrix buffer 3))
                (should (emacs-redisplay-glyph-row-line-number-disabled-p disabled-row)))
              (with-current-buffer buffer
                (remove-text-properties 1 2 '(display-line-numbers-disable nil)))
              (let* ((enabled-matrix (emacs-redisplay-redisplay-window handle window))
                     (enabled-row
                      (aref (emacs-redisplay-glyph-matrix-rows enabled-matrix) 0)))
                ;; Negative control: after the property is removed, rebuilding
                ;; the row cache must show its number again.
                (should-not (emacs-redisplay-glyph-row-line-number-disabled-p enabled-row))
                (should-not (equal "" (emacs-redisplay-test-dln--label
                                       (list (emacs-redisplay-glyph-row-glyphs enabled-row))
                                       columns))))))
        (when (buffer-live-p buffer) (kill-buffer buffer))
        (emacs-redisplay-shutdown handle)))))

(ert-deftest emacs-redisplay-test-dln/cursor-refresh-uses-cached-row-source-position ()
  (emacs-redisplay-test--with-fresh-world
    (let* ((handle (emacs-redisplay-init))
           (window (emacs-window-selected-window))
           (buffer (generate-new-buffer " *dln-source-position-cache*")))
      (unwind-protect
          (progn
            (with-current-buffer buffer
              (insert "one\ntwo\nthree\nfour\nfive\nsix\n")
              (setq-local display-line-numbers 'relative))
            (emacs-window-set-window-buffer window buffer)
            (emacs-window-set-window-point window 1)
            (let* ((matrix (emacs-redisplay-redisplay-window handle window))
                   (rows (emacs-redisplay-glyph-matrix-rows matrix))
                   (target nil)
                   (original (symbol-function
                              'emacs-redisplay--line-number-source-position))
                   (calls nil))
              (dotimes (i (length rows))
                (let ((row (aref rows i)))
                  (when (and (null target)
                             (> (emacs-redisplay-glyph-row-number-columns row) 0)
                             (integerp (emacs-redisplay-glyph-row-start-pos row)))
                    (setq target row))
                  (when (and (> (emacs-redisplay-glyph-row-number-columns row) 0)
                             (integerp (emacs-redisplay-glyph-row-start-pos row)))
                    (should (integerp
                             (emacs-redisplay-glyph-row-line-number-position-offset row))))))
              (should target)
              ;; The cached row-relative source position must match the
              ;; first non-synthetic glyph, including any row-position delta.
              (let* ((start (emacs-redisplay-glyph-row-start-pos target))
                     (offset
                      (emacs-redisplay-glyph-row-line-number-position-offset target)))
                (should (integerp offset))
                (should (= (+ start offset)
                           (emacs-redisplay--line-number-source-position
                            (emacs-redisplay-glyph-row-glyphs target)
                            (emacs-redisplay-glyph-row-used target)
                            (emacs-redisplay-glyph-row-pos-delta target) start))))
              ;; Positive case: cursor refresh uses only the cached position.
              (cl-letf (((symbol-function 'emacs-redisplay--line-number-source-position)
                         (lambda (&rest args)
                           (push args calls)
                           (apply original args))))
                (emacs-redisplay--refresh-cursor-only-numbered-rows matrix buffer 4))
              (should-not calls)
              ;; Negative control: clearing the cache must use the source-glyph
              ;; fallback instead of reading an absent cached position.
              (aset (emacs-redisplay--line-number-row-state target) 4 nil)
              (cl-letf (((symbol-function 'emacs-redisplay--line-number-source-position)
                         (lambda (&rest args)
                           (push args calls)
                           (apply original args))))
                (emacs-redisplay--refresh-cursor-only-numbered-rows matrix buffer 7))
              (should calls))))
        (when (buffer-live-p buffer) (kill-buffer buffer))
        (emacs-redisplay-shutdown handle))))

(ert-deftest emacs-redisplay-test-dln/cursor-refresh-fills-missing-row-lines-from-one-anchor ()
  (emacs-redisplay-test--with-fresh-world
    (let* ((handle (emacs-redisplay-init))
           (window (emacs-window-selected-window))
           (buffer (generate-new-buffer " *dln-row-line-anchor*")))
      (unwind-protect
          (progn
            (with-current-buffer buffer
              (insert "one\ntwo\nthree\nfour\nfive\nsix\nseven\neight")
              (setq-local display-line-numbers 'relative))
            (emacs-window-set-window-buffer window buffer)
            (emacs-window-set-window-point window 1)
            (let* ((matrix (emacs-redisplay-redisplay-window handle window))
                   (rows (emacs-redisplay-glyph-matrix-rows matrix))
                   (expected
                    (mapcar (lambda (row)
                              (emacs-redisplay-glyph-row-line-number-value row))
                            (append rows nil)))
                   (labels-before
                    (mapcar (lambda (row)
                              (substring (emacs-redisplay-glyph-row-text row) 0
                                         (emacs-redisplay-glyph-row-number-columns row)))
                            (append rows nil)))
                   (point (with-current-buffer buffer (goto-char 13) (point)))
                   (lookups 0)
                   (dirty (emacs-redisplay-glyph-matrix-dirty-set matrix))
                   (original (symbol-function 'emacs-redisplay--line-number-at)))
              (fillarray dirty nil)
              (dotimes (i (length rows))
                (let ((state
                       (emacs-redisplay--line-number-row-state (aref rows i))))
                  (when state (aset state 3 nil))))
              (let ((emacs-redisplay--cursor-number-label-only t))
                (cl-letf (((symbol-function 'emacs-redisplay--line-number-at)
                           (lambda (&rest args)
                             (setq lookups (1+ lookups))
                             (apply original args)))
                          ((symbol-function 'emacs-redisplay--line-number-row-hash)
                           (lambda (&rest _)
                             (error "label-only refresh recalculated row hash"))))
                  (emacs-redisplay--refresh-cursor-only-numbered-rows
                   matrix buffer point)))
              (should (= 1 lookups))
              ;; The GUI consumes row-state labels and paints a single gutter
              ;; block; core leaves glyphs/hashes alone on this branch.
              (should (equal labels-before
                             (mapcar (lambda (row)
                                       (substring
                                        (emacs-redisplay-glyph-row-text row) 0
                                        (emacs-redisplay-glyph-row-number-columns row)))
                                     (append rows nil))))
              ;; Relative label-only refresh dirties changed gutters only.
              ;; Some relative labels are unchanged after this move, and the
              ;; matrix also contains blank rows, so blanket invalidation is
              ;; no longer the right expectation.
              (should (cl-some #'identity (append dirty nil)))
              (dotimes (i (length rows))
                (when (aref dirty i)
                  (should (emacs-redisplay--line-number-row-state
                           (aref rows i)))))
              (dotimes (i (length rows))
                (let ((state
                       (emacs-redisplay--line-number-row-state (aref rows i))))
                  (when state
                    (should (= (nth i expected) (aref state 3))))))
              ;; Negative control: even when the old helper is made unusable,
              ;; the integrated row walk finds the point line and fills caches.
              (cl-letf (((symbol-function 'emacs-redisplay--cursor-only-numbered-point-line)
                         (lambda (&rest _)
                           (error "cursor refresh ran a separate point-line pass")))
                        ((symbol-function 'emacs-redisplay--line-number-at)
                         (lambda (&rest _)
                           (error "cursor refresh rescanned from point-min"))))
                (emacs-redisplay--refresh-cursor-only-numbered-rows
                 matrix buffer 1))))
        (when (buffer-live-p buffer) (kill-buffer buffer))
        (emacs-redisplay-shutdown handle)))))

(ert-deftest emacs-redisplay-test-dln/cursor-refresh-uses-known-row-without-recounting-lines ()
  (emacs-redisplay-test--with-fresh-world
    (let* ((handle (emacs-redisplay-init))
           (window (emacs-window-selected-window))
           (buffer (generate-new-buffer " *dln-cursor-row-fast-path*")))
      (unwind-protect
          (progn
            (with-current-buffer buffer
              (insert "one\ntwo\nthree\nfour\nfive\nsix\nseven\neight")
              (setq-local display-line-numbers 'relative))
            (emacs-window-set-window-buffer window buffer)
            (emacs-window-set-window-point window 1)
            (let* ((matrix (emacs-redisplay-redisplay-window handle window))
                   (rows (emacs-redisplay-glyph-matrix-rows matrix))
                   (point (with-current-buffer buffer (goto-char 13) (point)))
                   (cursor (emacs-redisplay--cursor-for-point matrix point))
                   (cursor-row (aref rows (car cursor)))
                   (cursor-state
                    (emacs-redisplay--line-number-row-state cursor-row))
                   (expected-line (aref cursor-state 3))
                   (dirty (emacs-redisplay-glyph-matrix-dirty-set matrix))
                   (lookups 0)
                   (original (symbol-function 'emacs-redisplay--line-number-row-state)))
              (should (integerp expected-line))
              (fillarray dirty nil)
              (let ((emacs-redisplay--cursor-number-label-only t))
                (cl-letf (((symbol-function 'emacs-redisplay--line-number-row-state)
                           (lambda (row)
                             (setq lookups (1+ lookups))
                             (funcall original row)))
                          ((symbol-function 'emacs-redisplay--line-number-after)
                           (lambda (&rest _)
                             (error "fast cursor refresh recomputed row lines"))))
                  (emacs-redisplay--refresh-cursor-only-numbered-rows
                   matrix buffer point cursor)))
              ;; r59c compares each cached relative label to avoid dirtying
              ;; unchanged gutters, so it visits numbered rows.  The known
              ;; cursor line still avoids recounting buffer lines.
              (should (> lookups 1))
              (should (cl-some #'identity (append dirty nil)))
              (dotimes (i (length dirty))
                (when (aref dirty i)
                  (should (emacs-redisplay-glyph-row-number-only-dirty-p
                           (aref rows i)))))
              ;; Negative control: without the already-computed row, the safe
              ;; fallback also walks the row cache to locate POINT.
              (setq lookups 0)
              (fillarray dirty nil)
              (let ((emacs-redisplay--cursor-number-label-only t))
                (cl-letf (((symbol-function 'emacs-redisplay--line-number-row-state)
                           (lambda (row)
                             (setq lookups (1+ lookups))
                             (funcall original row)))
                          ((symbol-function 'emacs-redisplay--line-number-at)
                           (lambda (&rest _)
                             (error "complete row cache unexpectedly missed point"))))
                  (emacs-redisplay--refresh-cursor-only-numbered-rows
                   matrix buffer point)))
              (should (> lookups 1))))
        (when (buffer-live-p buffer) (kill-buffer buffer))
        (emacs-redisplay-shutdown handle)))))

(ert-deftest emacs-redisplay-test-dln/cursor-number-face-cache-is-scoped-to-face-generation ()
  (let ((emacs-redisplay--face-generation 41)
        (emacs-redisplay--cursor-number-face-cache (make-hash-table :test #'eq))
        (emacs-redisplay--cursor-number-face-cache-generation -1)
        (calls nil))
    (cl-letf (((symbol-function 'emacs-redisplay-realize-face)
               (lambda (face) (push face calls) (list (cons :face face)))))
      (let ((first (emacs-redisplay--cursor-number-face-data 'line-number)))
        (should (equal first
                       (emacs-redisplay--cursor-number-face-data 'line-number)))
        (should (= 1 (length calls)))
        ;; Negative control: a distinct line-number face does not reuse this
        ;; entry, and a generation change realizes the same face again.
        (emacs-redisplay--cursor-number-face-data 'line-number-current-line)
        (should (= 2 (length calls)))
        (setq emacs-redisplay--face-generation 42)
        (emacs-redisplay--cursor-number-face-data 'line-number)
        (should (= 3 (length calls)))))))

(ert-deftest emacs-redisplay-test-dln/row-line-cache-is-rebuilt-after-line-insert ()
  (emacs-redisplay-test--with-fresh-world
    (let* ((handle (emacs-redisplay-init))
           (window (emacs-window-selected-window))
           (buffer (generate-new-buffer " *dln-line-cache-edit*")))
      (unwind-protect
          (progn
            (with-current-buffer buffer
              (insert "one\ntwo\nthree\nfour\nfive\nsix\n")
              (setq-local display-line-numbers t))
            (emacs-window-set-window-buffer window buffer)
            (emacs-window-set-window-point window 1)
            (emacs-redisplay-redisplay-window handle window)
            ;; A newline edit invalidates the cached row line values.  The
            ;; next layout must repopulate them from the current buffer.
            (with-current-buffer buffer (goto-char 1) (insert "\n"))
            (let* ((matrix (emacs-redisplay-redisplay-window handle window))
                   (rows (emacs-redisplay-glyph-matrix-rows matrix)))
              (dotimes (i (length rows))
                (let* ((row (aref rows i))
                       (columns (emacs-redisplay-glyph-row-number-columns row))
                       (start (emacs-redisplay-glyph-row-start-pos row)))
                  (when (and (> columns 0) (integerp start))
                    (should (= (emacs-redisplay-glyph-row-line-number-value row)
                               (with-current-buffer buffer
                                 (line-number-at-pos start))))
                    (should (= (emacs-redisplay-glyph-row-line-number-position-offset row)
                               (- (emacs-redisplay--line-number-source-position
                                   (emacs-redisplay-glyph-row-glyphs row)
                                   (emacs-redisplay-glyph-row-used row)
                                   (emacs-redisplay-glyph-row-pos-delta row)
                                   start)
                                  start))))))))
        (when (buffer-live-p buffer) (kill-buffer buffer))
        (emacs-redisplay-shutdown handle)))))

(ert-deftest emacs-redisplay-test-dln/relative-single-character-insert-keeps-local-row-and-gutter ()
  (emacs-redisplay-test--with-fresh-world
    (let* ((handle (emacs-redisplay-init))
           (window (emacs-window-selected-window))
           (buffer (generate-new-buffer " *dln-relative-insert*"))
           (branches nil))
      (unwind-protect
          (progn
            (with-current-buffer buffer
              (insert "one\ntwo\nthree\nfour\nfive\nsix\n")
              (setq-local display-line-numbers 'relative)
              (goto-char (point-min)))
            (emacs-window-set-window-buffer window buffer)
            (emacs-window-set-window-point window 1)
            (let* ((before (emacs-redisplay-redisplay-window handle window))
                   (before-rows (emacs-redisplay-glyph-matrix-rows before))
                   (prefixes
                    (mapcar (lambda (row)
                              (substring (emacs-redisplay-glyph-row-text row) 0
                                         (emacs-redisplay-glyph-row-number-columns row)))
                            (append before-rows nil))))
              (dotimes (i (length (emacs-redisplay-glyph-matrix-dirty-set before)))
                (aset (emacs-redisplay-glyph-matrix-dirty-set before) i nil))
              (with-current-buffer buffer (insert "x"))
              (let ((emacs-redisplay-window-branch-hook
                     (list (lambda (_window branch) (push branch branches)))))
                (let* ((after (emacs-redisplay-redisplay-window handle window))
                       (after-rows (emacs-redisplay-glyph-matrix-rows after))
                       (after-prefixes
                        (mapcar (lambda (row)
                                  (substring (emacs-redisplay-glyph-row-text row) 0
                                             (emacs-redisplay-glyph-row-number-columns row)))
                                (append after-rows nil)))
                       (dirty (emacs-redisplay-glyph-matrix-dirty-set after)))
                  (should (equal '(visible-insert) branches))
                  (should (equal prefixes after-prefixes))
                  (should (string-prefix-p
                           "xone"
                           (substring (emacs-redisplay-glyph-row-text
                                       (aref after-rows 0))
                                      (emacs-redisplay-glyph-row-number-columns
                                       (aref after-rows 0)))))
                  (dotimes (i (length after-rows))
                    (when (and (> (emacs-redisplay-glyph-row-number-columns
                                  (aref after-rows i)) 0)
                               (> (emacs-redisplay-glyph-row-start-pos
                                   (aref after-rows i)) 1))
                      (should-not (aref dirty i)))))))
        (when (buffer-live-p buffer) (kill-buffer buffer))
        (emacs-redisplay-shutdown handle))))))

(ert-deftest emacs-redisplay-test-dln/absolute-one-character-edit-does-not-renumber-other-rows ()
  (emacs-redisplay-test--with-fresh-world
    (let* ((handle (emacs-redisplay-init))
           (window (emacs-window-selected-window))
           (buffer (generate-new-buffer " *dln-absolute-edit*"))
           (branches nil))
      (unwind-protect
          (progn
            (with-current-buffer buffer
              (insert "one\ntwo\nthree\nfour\nfive\nsix\nseven\neight\n")
              (setq-local display-line-numbers t))
            (emacs-window-set-window-buffer window buffer)
            (emacs-window-set-window-point window 1)
            (let* ((before (emacs-redisplay-redisplay-window handle window))
                   (before-rows (emacs-redisplay-glyph-matrix-rows before))
                   (prefixes
                    (mapcar (lambda (row)
                              (let ((columns
                                     (emacs-redisplay-glyph-row-number-columns row)))
                                (substring (emacs-redisplay-glyph-row-text row) 0 columns)))
                            (append before-rows nil))))
              (let ((dirty (emacs-redisplay-glyph-matrix-dirty-set before)))
                (dotimes (i (length dirty)) (aset dirty i nil)))
              (with-current-buffer buffer
                (goto-char 10)
                (insert "x"))
              (let ((emacs-redisplay-window-branch-hook
                     (list (lambda (_window branch) (push branch branches)))))
                (let* ((after (emacs-redisplay-redisplay-window handle window))
                       (after-rows (emacs-redisplay-glyph-matrix-rows after))
                       (after-prefixes
                        (mapcar (lambda (row)
                                  (let ((columns
                                         (emacs-redisplay-glyph-row-number-columns row)))
                                    (substring (emacs-redisplay-glyph-row-text row)
                                               0 columns)))
                                (append after-rows nil)))
                       (dirty (emacs-redisplay-glyph-matrix-dirty-set after)))
                  (should (equal '(incremental) branches))
                  (should (equal prefixes after-prefixes))
                  (dotimes (i (length after-rows))
                    (let* ((row (aref after-rows i))
                           (start (emacs-redisplay-glyph-row-start-pos row)))
                      (when (and (> (emacs-redisplay-glyph-row-number-columns row) 0)
                                 (not (equal start 9)))
                        (should-not (aref dirty i)))))))))
        (when (buffer-live-p buffer) (kill-buffer buffer))
        (emacs-redisplay-shutdown handle)))))

(ert-deftest emacs-redisplay-test-dln/absolute-cursor-move-refreshes-only-current-line-faces ()
  (emacs-redisplay-test--with-fresh-world
    (let* ((handle (emacs-redisplay-init))
           (window (emacs-window-selected-window))
           (buffer (generate-new-buffer " *dln-absolute-cursor*"))
           (branches nil))
      (unwind-protect
          (progn
            (with-current-buffer buffer
              (insert "one\ntwo\nthree\nfour\nfive\nsix\n")
              (setq-local display-line-numbers t))
            (emacs-window-set-window-buffer window buffer)
            (emacs-window-set-window-point window 1)
            (let* ((before (emacs-redisplay-redisplay-window handle window))
                   (rows (emacs-redisplay-glyph-matrix-rows before)))
              (dotimes (i (length (emacs-redisplay-glyph-matrix-dirty-set before)))
                (aset (emacs-redisplay-glyph-matrix-dirty-set before) i nil))
              (with-current-buffer buffer (goto-char 9))
              (emacs-window-set-window-point window 9)
              (let ((emacs-redisplay-window-branch-hook
                     (list (lambda (_window branch) (push branch branches)))))
                (let* ((after (emacs-redisplay-redisplay-window handle window))
                       (after-rows (emacs-redisplay-glyph-matrix-rows after))
                       (dirty (emacs-redisplay-glyph-matrix-dirty-set after)))
                  (should (equal '(cursor) branches))
                  (should (eq 'line-number
                              (emacs-redisplay-glyph-face
                               (aref (emacs-redisplay-glyph-row-glyphs
                                      (aref after-rows 0)) 0))))
                  (should (eq 'line-number-current-line
                              (emacs-redisplay-glyph-face
                               (aref (emacs-redisplay-glyph-row-glyphs
                                      (aref after-rows 2)) 0))))
                  (should (aref dirty 0))
                  (should-not (aref dirty 1))
                  (should (aref dirty 2))
                  (should (emacs-redisplay-glyph-row-number-only-dirty-p
                           (aref after-rows 0)))
                  (should (emacs-redisplay-glyph-row-number-only-dirty-p
                           (aref after-rows 2)))
                  (should (= (length rows) (length after-rows)))))))
        (when (buffer-live-p buffer) (kill-buffer buffer))
        (emacs-redisplay-shutdown handle)))))

(ert-deftest emacs-redisplay-test-dln/disabling-numbers-clears-stale-gutter-columns ()
  (emacs-redisplay-test--with-fresh-world
    (let* ((handle (emacs-redisplay-init))
           (window (emacs-window-selected-window))
           (buffer (generate-new-buffer " *dln-disable*")))
      (unwind-protect
          (progn
            (with-current-buffer buffer
              (insert "one\ntwo\nthree\n")
              (setq-local display-line-numbers t))
            (emacs-window-set-window-buffer window buffer)
            (emacs-window-set-window-point window 1)
            (emacs-redisplay-redisplay-window handle window)
            (with-current-buffer buffer (setq-local display-line-numbers nil))
            (let* ((matrix (emacs-redisplay-redisplay-window handle window))
                   (rows (emacs-redisplay-glyph-matrix-rows matrix)))
              (dotimes (i (length rows))
                (should (= 0 (emacs-redisplay-glyph-row-number-columns
                              (aref rows i)))))
              (with-current-buffer buffer (setq-local display-line-numbers t))
              (let ((reenabled (emacs-redisplay-redisplay-window handle window)))
                ;; Negative control: enabling numbers again restores the gutter.
                (should (> (emacs-redisplay-glyph-row-number-columns
                            (aref (emacs-redisplay-glyph-matrix-rows reenabled) 0))
                           0)))))
        (when (buffer-live-p buffer) (kill-buffer buffer))
        (emacs-redisplay-shutdown handle)))))
