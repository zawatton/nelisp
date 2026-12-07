;;; redisplay-incremental.el --- Shared row reuse and GUI damage regressions -*- lexical-binding: t; -*-
(require 'ert)
(require 'cl-lib)
(require 'emacs-redisplay)
(require 'nelisp-gui-pango)
(require 'nelisp-gui-frontend)
(require 'emacs-frame-builtins)
(require 'emacs-edit-builtins)
(require 'emacs-command-loop)
(defvar nelisp-gui-frontend--renderer)
(defvar org-fold-core-style)

(ert-deftest gui-incremental/string-columns-fast-ascii-preserves-wide-and-combining-chars ()
  (should (= 9 (emacs-frame-pixels-string-columns "abc\n12\t3" 8)))
  (should (= 5 (emacs-frame-pixels-string-columns (concat "a" (string #x301) "日本")))))

(ert-deftest gui-incremental/startup-redisplay-uses-row-damage ()
  (let ((nelisp-gui-frontend--in-loop nil)
        (nelisp-gui-pango-force-paint nil)
        (nelisp-gui-frontend--startup-paint-time 42.0)
        (paint-calls 0))
    (cl-letf (((symbol-function 'nelisp-gui-frontend--startup-redisplay)
               (lambda ()
                 (setq paint-calls (1+ paint-calls))
                 (should (= nelisp-gui-frontend--startup-paint-time 0.0)))))
      (nelisp-gui-frontend--startup-redisplay-now)
      (should-not nelisp-gui-pango-force-paint)
      (should (= paint-calls 1))))
  (let ((nelisp-gui-frontend--in-loop t)
        (nelisp-gui-frontend--painting nil)
        (nelisp-gui-frontend--state nil)
        (paint-calls 0))
    (cl-letf (((symbol-function 'nelisp-gui-frontend--paint)
               (lambda () (setq paint-calls (1+ paint-calls)))))
      (nelisp-gui-frontend--startup-redisplay-now)
      (should (= paint-calls 1)))))

(ert-deftest gui-incremental/in-loop-redisplay-suppresses-reentrant-paint ()
  (let ((nelisp-gui-frontend--painting t) (calls 0))
    (nelisp-gui-frontend--paint-reentrant-guard
     (lambda () (setq calls (1+ calls))))
    (should (= calls 0)))
  (let ((nelisp-gui-frontend--painting nil) (calls 0))
    (nelisp-gui-frontend--paint-reentrant-guard
     (lambda () (setq calls (1+ calls))))
    (should (= calls 1))))

(ert-deftest gui-incremental/posn-cell-applies-row-y-correction ()
  (let* ((cell (list 'window 10 8 100 9 18 0 4 "x" 0))
         (corrected (emacs-frame-pixels--cell-with-y-correction cell 27)))
    (should (= 127 (nth 3 corrected)))
    (should (= 100 (nth 3 cell)))
    (should (eq cell
                (emacs-frame-pixels--cell-with-y-correction cell 0)))))

(ert-deftest gui-incremental/posn-uses-current-gui-cell-query ()
  (let ((nelisp-gui-frontend--redisplay 'handle)
        (nelisp-gui-frontend--painting nil)
        (calls nil))
    (cl-letf (((symbol-function 'emacs-frame-pixels-query)
               (lambda (operation &rest args)
                 (push (cons operation args) calls)
                 (pcase operation
                   (:cell-at-point (list 'window 10 8 100 9 18 0 4 "x" 0))
                   (:row-y-correction 0))))
              ((symbol-function 'emacs-frame-pixels-cell-posn)
               (lambda (&rest _args) 'current-cell)))
      (should (eq 'current-cell
                  (emacs-frame-pixels-posn-at-point 10 'window)))
      (should (equal (caar (last calls)) :cell-at-point))
      (should (equal (caar calls) :row-y-correction)))))

(ert-deftest gui-incremental/variable-row-heights-drive-pixel-viewport ()
  (let* ((first (emacs-redisplay--make-glyph :char ?a :pixel-height 27))
         (second (emacs-redisplay--make-glyph :char ?b))
         (third (emacs-redisplay--make-glyph :char ?c :pixel-height 27))
         (entries (list (list (vector first) 1 2)
                        (list (vector second) 2 3)
                        (list (vector third) 3 4)))
         (row-a (emacs-redisplay--make-glyph-row :pixel-height 27))
         (row-b (emacs-redisplay--make-glyph-row))
         (row-c (emacs-redisplay--make-glyph-row :pixel-height 27))
         (matrix (emacs-redisplay--make-glyph-matrix
                  :rows (vector row-a row-b row-c)
                  :line-cache [(:source) (:source) (:source)])))
    (should (= 27 (emacs-redisplay--entry-pixel-height (car entries) 18)))
    (should (= 2 (emacs-redisplay--entries-visible-pixel-count entries 2 18 3)))
    (should (equal [0 9 9]
                   (emacs-redisplay--matrix-pixel-row-offsets matrix 18)))
    (should-not (emacs-redisplay--matrix-pixel-row-offsets
                 (emacs-redisplay--make-glyph-matrix
                  :rows (vector row-b) :line-cache [(:source)]) 18))))

(ert-deftest gui-incremental/variable-height-source-reuses-equal-rows ()
  (let* ((emacs-redisplay--pixel-variable-row-height-p t)
         (text (propertize "heading with 日本語\n" 'face 'default))
         (key (list text 80 nil nil nil nil nil nil nil))
         (row (vector :cached-row))
         (old (list (cons key (cons 10 (list row)))))
         (result (emacs-redisplay--source-value key 10 29 old nil)))
    (should (eq row (cadr result)))))

(ert-deftest gui-incremental/prepare-redisplay-precompiles-after-loading ()
  "Startup registers redisplay hot paths after loading the complete engine."
  (let (calls)
    (cl-letf (((symbol-function 'nelisp-gui-frontend--ensure-full-redisplay)
               (lambda () (push 'loaded calls)))
              ((symbol-function 'emacs-redisplay--precompile-hot-path-functions)
               (lambda () (push 'compiled calls))))
      (nelisp-gui-frontend--prepare-redisplay))
    (should (equal '(loaded compiled) (nreverse calls)))))

(ert-deftest gui-incremental/pango-paint-consumes-matrix-damage ()
  (let ((matrix (emacs-redisplay--make-glyph-matrix
                 :rows [] :width 10 :height 3 :dirty-set [t nil t])))
    (nelisp-gui-pango--consume-matrix-damage matrix)
    (should (equal [nil nil nil]
                   (emacs-redisplay-glyph-matrix-dirty-set matrix)))))

(ert-deftest gui-incremental/pango-keeps-an-unchanged-text-inset-write-free ()
  (let ((inset 8) (writes 0))
    (cl-letf (((symbol-function 'emacs-window-window-parameter)
               (lambda (_window parameter)
                 (and (eq parameter 'text-pixel-inset) inset)))
              ((symbol-function 'emacs-window-set-window-parameter)
               (lambda (_window _parameter value)
                 (setq writes (1+ writes) inset value))))
      (nelisp-gui-pango--set-window-text-pixel-inset 'window 8)
      (should (= writes 0))
      (nelisp-gui-pango--set-window-text-pixel-inset 'window 9)
      (should (= writes 1))
      (should (= inset 9)))))

(ert-deftest gui-incremental/pango-resizes-window-row-cache-between-paints ()
  (let* ((renderer (make-vector 11 nil))
         (old-cache (make-vector 34 nil))
         (old-row (vector :row))
         (fingerprint (vector :same)))
    (aset old-cache 0 old-row)
    (aset renderer 8 (list (cons 'window old-cache)))
    ;; Growing adds empty slots without discarding valid rows.  Shrinking then
    ;; reuses the larger cache, so a folded matrix does not force a full walk.
    (let* ((first-paint (nelisp-gui-pango--window-row-cache
                         renderer 'window 34))
           (second-paint (nelisp-gui-pango--window-row-cache
                          renderer 'window 36))
           (grown-cache (aref second-paint 0))
           (third-paint (nelisp-gui-pango--window-row-cache
                         renderer 'window 34)))
      (should-not (aref first-paint 1))
      (should (eq old-cache (aref first-paint 0)))
      (should (aref second-paint 1))
      (should (= 36 (length grown-cache)))
      (should-not (eq old-cache grown-cache))
      (should (eq old-row (aref grown-cache 0)))
      (should (null (aref grown-cache 35)))
      (should (eq grown-cache (cdr (assq 'window (aref renderer 8)))))
      (should-not (aref third-paint 1))
      (should (eq grown-cache (aref third-paint 0)))
      (should
       (nelisp-gui-pango--skip-unchanged-rows-p
        nil (aref third-paint 1) (assq 'window (aref renderer 8))
        fingerprint fingerprint [nil nil] nil 36 34)))))

(ert-deftest gui-incremental/pango-short-paint-skips-clean-matrices-with-stationary-cursor ()
  (let ((fingerprint (vector :same)))
    (should (nelisp-gui-pango--dirty-set-empty-p [nil nil]))
    (should-not (nelisp-gui-pango--dirty-set-empty-p [nil t]))
    (should (nelisp-gui-pango--skip-unchanged-rows-p
             nil nil '(window . rows) fingerprint fingerprint [nil nil] nil 3 3))
    (should-not (nelisp-gui-pango--skip-unchanged-rows-p
                 t nil '(window . rows) fingerprint fingerprint [nil nil] nil 3 3))
    (should-not (nelisp-gui-pango--skip-unchanged-rows-p
                 nil nil '(window . rows) fingerprint (vector :changed) [nil nil] nil 3 3))
    (should-not (nelisp-gui-pango--skip-unchanged-rows-p
                 nil nil '(window . rows) fingerprint fingerprint [nil t] nil 3 3))
    (let ((dirty (make-bool-vector 3 nil)))
      (should (nelisp-gui-pango--dirty-set-empty-p dirty))
      (aset dirty 1 t)
      (should-not (nelisp-gui-pango--dirty-set-empty-p dirty))
      (should-not
       (nelisp-gui-pango--skip-unchanged-rows-p
        nil nil '(window . rows) fingerprint fingerprint dirty nil 3 3)))
    (should (nelisp-gui-pango--skip-unchanged-rows-p
             nil t '(window . rows) fingerprint fingerprint [nil nil] nil 3 3))
    (should-not (nelisp-gui-pango--skip-unchanged-rows-p
                 nil nil '(window . rows) fingerprint fingerprint [nil nil] t 3 3))
    (should-not (nelisp-gui-pango--skip-unchanged-rows-p
                 nil nil nil fingerprint fingerprint [nil nil] nil 3 3))))

(ert-deftest gui-incremental/pango-cursor-only-paint-scans-damaged-rows ()
  (let ((old (make-vector 24 :same))
        (new (make-vector 24 :same))
        (dirty (make-bool-vector 3 nil)))
    (aset old 2 10)
    (aset old 7 10)
    (aset old 23 10)
    (aset new 2 11)
    (aset new 7 11)
    (aset new 23 11)
    (should
     (nelisp-gui-pango--cursor-only-row-scan-p
      nil old new dirty t [(:row) (:row) (:row)] 3))
    (should (nelisp-gui-pango--dirty-set-empty-p dirty))
    (aset dirty 1 t)
    (should-not (nelisp-gui-pango--dirty-set-empty-p dirty))
    (should
     (nelisp-gui-pango--cursor-only-row-scan-p
      nil old new dirty t [(:row) (:row) (:row)] 3))
    (should
     (nelisp-gui-pango--cursor-only-row-scan-p
      nil old new [nil nil nil] t [(:row) (:row) (:row)] 3))
    (should-not
     (nelisp-gui-pango--cursor-only-row-scan-p
      nil old new [nil nil nil] nil [(:row) (:row) (:row)] 3))
    (should-not
     (nelisp-gui-pango--cursor-only-row-scan-p
      nil old new [nil nil nil] t [(:row) nil (:row)] 3))
    (aset new 4 :changed)
    (should-not
     (nelisp-gui-pango--cursor-only-row-scan-p
      nil old new [nil nil nil] t [(:row) (:row) (:row)] 3))))

(ert-deftest gui-incremental/pango-reuses-scene-only-with-no-pending-redraw ()
  (let ((previous (list (list (list (list 'window nil nil)) nil nil nil)
                        nil nil nil)))
    (should (nelisp-gui-pango--reuse-scene-p
             previous '(window) nil nil))
    (should-not (nelisp-gui-pango--reuse-scene-p
                 previous '(window) t nil))
    (should-not (nelisp-gui-pango--reuse-scene-p
                 previous '(window) nil t))
    (should-not (nelisp-gui-pango--reuse-scene-p
                 previous '(other-window) nil nil))
    (should-not (nelisp-gui-pango--reuse-scene-p
                 nil '(window) nil nil))))

(ert-deftest gui-incremental/pango-reuses-saved-clean-matrix-fingerprint ()
  (let ((nelisp-gui-pango--matrix-fingerprints nil)
        (renderer (vector :renderer))
        (matrix-fingerprint (vector :same)))
    (nelisp-gui-pango--save-matrix-fingerprints
     renderer (list (cons 'window matrix-fingerprint)))
    (let ((saved (nelisp-gui-pango--cached-matrix-fingerprint renderer 'window)))
      (nelisp-gui-pango--save-matrix-fingerprints
       renderer (list (cons 'window saved)))
      (should (eq saved
                  (nelisp-gui-pango--cached-matrix-fingerprint renderer 'window))))))

(ert-deftest gui-incremental/pango-metric-row-coalesces-equal-runs ()
  (let* ((nelisp-gui-pango-cell-width 8)
         (nelisp-gui-pango-font "Default")
         (nelisp-gui-pango--row-input nil)
         (nelisp-gui-pango--region nil)
         (glyphs (vector
                  (emacs-redisplay--make-glyph
                   :char ?a :width 1 :pixel-advance 7 :pixel-family "Fallback")
                  (emacs-redisplay--make-glyph
                   :char ?b :width 1 :pixel-advance 6 :pixel-family "Fallback")
                  (emacs-redisplay--make-glyph
                   :char ?c :width 1 :pixel-advance 8 :pixel-family "Fallback")))
         (row (emacs-redisplay--make-glyph-row
               :glyphs glyphs :used 3 :direction 'left-to-right))
         calls)
    (cl-letf (((symbol-function 'nelisp-gui-pango-run)
               (lambda (&rest args) (push args calls))))
      (nelisp-gui-pango-row nil row 0 0 3))
    (should (= 1 (length calls)))
    (should (equal "abc" (nth 1 (car calls))))
    (should (= 3 (nth 5 (car calls))))
    (should (= 21 (nth 7 (car calls))))
    (should (equal "Fallback" (nth 8 (car calls))))))

(ert-deftest gui-incremental/visible-eob-insert-rebuilds-only-final-row ()
  (gui-incremental--world
   (let* ((buffer (generate-new-buffer " *visible-eob*"))
          (window (emacs-window-selected-window))
          (handle (emacs-redisplay-init))
          sizes)
     (unwind-protect
         (progn
           (with-current-buffer buffer
             (insert "hidden\nend")
             (setq-local buffer-invisibility-spec '((outline . t))
                         mode-line-format nil)
             (let ((overlay (make-overlay 1 7 buffer)))
               (overlay-put overlay 'invisible 'outline))
             (goto-char (point-max)))
           (emacs-window-set-window-buffer window buffer)
           (emacs-window-set-window-start window 1)
           (emacs-window-set-window-point window 8)
           (with-current-buffer buffer (goto-char 8))
           (emacs-redisplay-redisplay-window handle window)
           (with-current-buffer buffer (goto-char 8) (insert "x"))
           (emacs-window-set-window-point window 9)
           (cl-letf (((symbol-function 'emacs-redisplay--display-tokens)
                      (let ((original (symbol-function 'emacs-redisplay--display-tokens)))
                        (lambda (text &rest args)
                          (push (length text) sizes)
                          (apply original text args))))
                     ((symbol-function 'emacs-redisplay--redisplay-window-rebuild)
                      (lambda (&rest _) (ert-fail "full window rebuild used"))))
             (emacs-redisplay-redisplay-window handle window))
           (should sizes)
           (should (<= (apply #'max sizes) 4))
           (let* ((matrix (emacs-redisplay-glyph-matrix handle window))
                  (cursor (emacs-redisplay-glyph-matrix-cursor matrix))
                  (row (aref (emacs-redisplay-glyph-matrix-rows matrix)
                             (car cursor))))
             (should (equal "xend" (emacs-redisplay-glyph-row-text row)))
             (should (aref (emacs-redisplay-glyph-matrix-dirty-set matrix)
                           (car cursor)))))
       (kill-buffer buffer)))))

(ert-deftest gui-incremental/word-wrapped-visible-continuation-insert-rebuilds-only-one-row ()
  (gui-incremental--world
   (let* ((buffer (generate-new-buffer " *word-wrapped-visible-continuation*"))
          (window (emacs-window-selected-window))
          (handle (emacs-redisplay-init))
          (insert-point 90)
          old-fingerprint sizes)
     (unwind-protect
         (progn
           (with-current-buffer buffer
             (insert (make-string 100 ?a))
             (setq-local word-wrap t mode-line-format nil
                         font-lock-mode t jit-lock-mode t)
             (goto-char insert-point))
           (emacs-window-set-window-buffer window buffer)
           (emacs-window-set-window-start window 1)
           ;; Model the command-loop boundary where buffer point has moved
           ;; but the selected window still stores an older position.
           (emacs-window-set-window-point window (+ insert-point 5))
           (let* ((matrix (emacs-redisplay-redisplay-window handle window))
                  (cursor (emacs-redisplay-glyph-matrix-cursor matrix))
                  (row (aref (emacs-redisplay-glyph-matrix-rows matrix)
                             (car cursor))))
             (setq old-fingerprint
                   (copy-sequence (emacs-redisplay-glyph-matrix-fingerprint matrix)))
             (should (emacs-redisplay-glyph-row-continuation-p row)))
           ;; The command loop has advanced buffer point, but has not yet
           ;; synchronized the selected window's stored point.
           (with-current-buffer buffer (goto-char insert-point) (insert "x"))
           (cl-letf (((symbol-function 'emacs-redisplay--snapshot-fingerprint)
                      (let ((original (symbol-function 'emacs-redisplay--snapshot-fingerprint)))
                        (lambda (&rest args)
                          (let ((fingerprint (apply original args)))
                            ;; Model the extra character-tick advance observed
                            ;; when font lock decorates the inserted glyph.
                            (when (= (aref fingerprint 1)
                                     (1+ (aref old-fingerprint 1)))
                              (aset fingerprint 5 (+ (aref old-fingerprint 5) 2))
                              (aset fingerprint 39 (+ (aref old-fingerprint 39) 3)))
                            fingerprint))))
                     ((symbol-function 'emacs-redisplay--display-tokens)
                      (let ((original (symbol-function 'emacs-redisplay--display-tokens)))
                        (lambda (text &rest args)
                          (push (length text) sizes)
                          (apply original text args))))
                     ((symbol-function 'emacs-redisplay--redisplay-window-rebuild)
                      (lambda (&rest _) (ert-fail "wrapped continuation insert rebuilt the window"))))
             (emacs-redisplay-redisplay-window handle window))
           (should sizes)
           (should (<= (apply #'max sizes) 32))
           (should (= (1+ insert-point) (emacs-window-window-point window)))
           (let* ((matrix (emacs-redisplay-glyph-matrix handle window))
                  (cursor (emacs-redisplay-glyph-matrix-cursor matrix))
                  (row (aref (emacs-redisplay-glyph-matrix-rows matrix)
                             (car cursor))))
             (should (string-match-p "x" (emacs-redisplay-glyph-row-text row)))
             (should (aref (emacs-redisplay-glyph-matrix-dirty-set matrix)
                           (car cursor)))))
       (kill-buffer buffer)))))


(ert-deftest gui-incremental/hidden-insert-shifts-rows-without-layout ()
  (let* ((buffer (generate-new-buffer " *hidden-insert*"))
         (window (emacs-window-selected-window))
         (handle (emacs-redisplay-init)))
    (unwind-protect
        (progn
          (with-current-buffer buffer
            (insert "hidden\nend")
            (setq-local buffer-invisibility-spec '((outline . t))
                        mode-line-format nil
                        font-lock-mode t jit-lock-mode t)
            (put-text-property 1 8 'invisible 'outline)
            ;; Model font-lock/JIT decorating the inserted character in the
            ;; command loop.  The property update can advance the character
            ;; tick by one more than the insertion itself.
            (add-hook 'after-change-functions
                      (lambda (begin end _old-length)
                        (when (= (- end begin) 1)
                          (put-text-property begin end 'invisible 'outline)))
                      nil t)
            (goto-char 4))
          (emacs-window-set-window-buffer window buffer)
          (emacs-window-set-window-start window 1)
          (emacs-window-set-window-point window 4)
          (let* ((matrix (emacs-redisplay-redisplay-window handle window))
                 (rows (emacs-redisplay-glyph-matrix-rows matrix))
                 (row (cl-loop for i below (length rows)
                               for candidate = (aref rows i)
                               when (string-suffix-p
                                     "end" (emacs-redisplay-glyph-row-text candidate))
                               return candidate))
                 (start (and row (emacs-redisplay-glyph-row-start-pos row)))
                 (end (and row (emacs-redisplay-glyph-row-end-pos row)))
                 (glyphs (and row (emacs-redisplay-glyph-row-glyphs row)))
                 (used (and row (emacs-redisplay-glyph-row-used row)))
                 (last-position
                  (and row (> used 0)
                       (emacs-redisplay--effective-buf-pos row
                                                          (aref glyphs (1- used))))))
            (should row)
            (should (equal "...end" (emacs-redisplay-glyph-row-text row)))
            (with-current-buffer buffer (goto-char 4) (insert "x") (put-text-property 4 5 'invisible 'outline))
            ;; Leave the selected window point stale as it can be at the
            ;; command-loop boundary; the hidden fast path must sync it.
            (set-buffer buffer)
            (cl-letf (((symbol-function 'emacs-redisplay--redisplay-window-rebuild)
                       (lambda (&rest _) (ert-fail "hidden insert rebuilt the window"))))
              (emacs-redisplay-redisplay-window handle window))
            (should (equal "...end" (emacs-redisplay-glyph-row-text row)))
            (should (= 5 (emacs-window-window-point window)))
            (should (= start (emacs-redisplay-glyph-row-start-pos row)))
            (should (= (1+ end) (emacs-redisplay-glyph-row-end-pos row)))
            (should (= (1+ last-position)
                       (emacs-redisplay--effective-buf-pos
                        row (aref glyphs (1- used)))))))
      (kill-buffer buffer))))

(ert-deftest gui-incremental/cursor-only-line-spans-compare-rendered-values ()
  (let* ((mode-spans (list (cons "mode" 'mode-line)))
         (header-spans nil)
         (old (list mode-spans header-spans "mode" "" nil nil))
         (same (list mode-spans header-spans "mode" "" 'new-key 'new-key))
         (equal-but-distinct
          (list (list (cons "mode" 'mode-line)) header-spans "mode" "" nil nil)))
    (should (emacs-redisplay--cursor-only-line-spans-unchanged-p old same))
    (should
     (emacs-redisplay--cursor-only-line-spans-unchanged-p
      old equal-but-distinct))))

(ert-deftest gui-incremental/hidden-insert-command-loop-path-shifts-rows ()
  (let* ((buffer (generate-new-buffer " *hidden-insert-command-loop*"))
         (window (emacs-window-selected-window))
         (handle (emacs-redisplay-init))
         (emacs-command-loop--unread-events nil)
         (emacs-command-loop-input-poll-function nil)
         (unread-command-events nil)
         (pre-command-hook nil)
         (post-command-hook nil)
         (local-map (emacs-keymap-make-sparse-keymap))
         (old-fingerprint nil)
         (guard-called nil)
         (guard-result nil)
         (guard (symbol-function 'emacs-redisplay--hidden-insert-only-p)))
    (unwind-protect
        (progn
          (with-current-buffer buffer
            (insert "hidden\nend")
            (setq-local buffer-invisibility-spec '((outline . t))
                        mode-line-format nil
                        font-lock-mode t jit-lock-mode t)
            (put-text-property 1 8 'invisible 'outline)
            (goto-char 4))
          (emacs-window-set-window-buffer window buffer)
          (emacs-window-set-window-start window 1)
          (emacs-window-set-window-point window 4)
          (setq old-fingerprint
                (copy-sequence
                 (emacs-redisplay-glyph-matrix-fingerprint
                  (emacs-redisplay-redisplay-window handle window))))
          (emacs-keymap-define-key local-map "x" 'self-insert-command)
          (with-current-buffer buffer
            (setq emacs-keymap-local-map local-map)
            (goto-char 4))
          (emacs-command-loop-reset)
          (with-current-buffer buffer
            (should (eq 'self-insert-command
                        (emacs-command-loop--lookup-command [?x])))
            (emacs-command-loop-feed-events ?x)
            (emacs-command-loop-step))
          (should (= 5 (with-current-buffer buffer (point))))
          (should (emacs-redisplay--point-hidden-p buffer 4))
          (should (emacs-redisplay--point-hidden-p buffer 5))
          (cl-letf (((symbol-function 'emacs-redisplay--hidden-insert-only-p)
                     (lambda (&rest args)
                       (setq guard-called t
                            guard-result (apply guard args))
                      (let ((old (nth 3 args)) (new (nth 4 args)))
                        guard-result)))
                    ((symbol-function 'emacs-redisplay--snapshot-fingerprint)
                     (let ((original (symbol-function 'emacs-redisplay--snapshot-fingerprint)))
                       (lambda (&rest args)
                         (let ((fingerprint (apply original args)))
                           ;; Reproduce the real-config guard-20 trace: the
                           ;; buffer tick advances twice while the character
                           ;; tick advances once for a command-loop insertion.
                           (when (and (= (aref fingerprint 1)
                                         (1+ (aref old-fingerprint 1)))
                                      (> (length fingerprint) 39))
                             (aset fingerprint 5 (+ (aref old-fingerprint 5) 2))
                             (aset fingerprint 39 (+ (aref old-fingerprint 39) 1)))
                           fingerprint))))
                    ((symbol-function 'emacs-redisplay--redisplay-window-rebuild)
                     (lambda (&rest _) (ert-fail "command-loop hidden insert rebuilt"))))
            (emacs-redisplay-redisplay-window handle window))
          (should guard-called)
          (should guard-result)
          (should (= 5 (emacs-window-window-point window))))
      (emacs-command-loop-reset)
      (kill-buffer buffer))))

(ert-deftest gui-incremental/org-visible-heading-at-fold-boundary-reuses-rows ()
  (require 'org)
  (let* ((buffer (generate-new-buffer " *org-visible-fold-boundary*"))
         (window (emacs-window-selected-window))
         (handle (emacs-redisplay-init))
         (visible-point nil))
    (unwind-protect
        (progn
          (with-current-buffer buffer
            (insert "* Visible parent heading\n")
            (insert "** Folded child heading\n")
            (dotimes (_ 8) (insert "Public hidden body text.\n"))
            (insert "* Visible next heading\n")
            (org-mode)
            (org-show-all)
            (goto-char (point-min))
            (org-cycle)
            (goto-char (point-min))
            (search-forward "* Visible parent heading")
            (setq visible-point (1- (point))))
          (emacs-window-set-window-buffer window buffer)
          (set-buffer buffer)
          (goto-char visible-point)
          (emacs-window-set-window-start window 1)
          (emacs-window-set-window-point window visible-point)
          (let* ((matrix (emacs-redisplay-redisplay-window handle window))
                 (rows (emacs-redisplay-glyph-matrix-rows matrix))
                 (unchanged-index
                  (cl-loop for index below (length rows)
                           when (string-match-p
                                 "Visible next heading"
                                 (emacs-redisplay-glyph-row-text (aref rows index)))
                           return index))
                 (unchanged-row (and unchanged-index (aref rows unchanged-index)))
                 (unchanged-text (and unchanged-row
                                      (emacs-redisplay-glyph-row-text unchanged-row))))
            (should-not (emacs-redisplay--point-hidden-p buffer visible-point))
            (should (string-match-p "Visible parent heading"
                                    (emacs-redisplay-glyph-row-text (aref rows 0))))
            (should unchanged-index)
            (should (> unchanged-index 0))
            (with-current-buffer buffer
              (goto-char visible-point)
              (insert "x")
              (goto-char (1+ visible-point)))
            (emacs-window-set-window-point window (1+ visible-point))
            (cl-letf (((symbol-function 'emacs-redisplay--redisplay-window-rebuild)
                       (lambda (&rest _) (ert-fail "Visible folded-boundary insert rebuilt rows"))))
              (should (eq matrix (emacs-redisplay-redisplay-window handle window))))
            (should (string-match-p "Visible parent headinxg"
                                    (emacs-redisplay-glyph-row-text (aref rows 0))))
            (should (eq unchanged-row (aref rows unchanged-index)))
            (should (equal unchanged-text
                           (emacs-redisplay-glyph-row-text unchanged-row)))))
      (when (buffer-live-p buffer) (kill-buffer buffer)))))

(ert-deftest gui-incremental/org-folded-boundary-insert-reuses-visible-rows ()
  (require 'org)
  (let* ((buffer (generate-new-buffer " *org-folded-boundary*"))
         (window (emacs-window-selected-window))
         (handle (emacs-redisplay-init))
         (hidden-point nil))
    (unwind-protect
        (progn
          (with-current-buffer buffer
            (insert "* Visible parent heading\n")
            (insert "** Folded child heading\n")
            (dotimes (_ 8) (insert "Public hidden body text.\n"))
            (insert "* Visible next heading\n")
            (org-mode)
            (org-show-all)
            (goto-char (point-min))
            (org-cycle)
            (goto-char (point-min))
            (search-forward "** Folded child heading")
            (backward-char (length "** Folded child heading"))
            (setq hidden-point (point)))
          (emacs-window-set-window-buffer window buffer)
          (emacs-window-set-window-start window 1)
          (emacs-window-set-window-point window hidden-point)
          (let* ((matrix (emacs-redisplay-redisplay-window handle window))
                 (rows (emacs-redisplay-glyph-matrix-rows matrix))
                 (visible-row (aref rows 0))
                 (visible-text (emacs-redisplay-glyph-row-text visible-row)))
            (should (emacs-redisplay--point-hidden-p buffer hidden-point))
            (should (string-match-p "Visible parent heading" visible-text))
            (with-current-buffer buffer
              (goto-char hidden-point)
              (insert "x"))
            (emacs-window-set-window-point window (1+ hidden-point))
            (cl-letf (((symbol-function 'emacs-redisplay--redisplay-window-rebuild)
                       (lambda (&rest _) (ert-fail "Org folded-boundary insert rebuilt rows"))))
              (should (eq matrix (emacs-redisplay-redisplay-window handle window))))
            (should (equal visible-text (emacs-redisplay-glyph-row-text visible-row)))
            (should (emacs-redisplay--point-hidden-p buffer (1+ hidden-point)))))
      (when (buffer-live-p buffer) (kill-buffer buffer)))))

(ert-deftest gui-incremental/pango-row-coalesces-wide-equal-face-glyphs ()
  (let* ((nelisp-gui-pango-cell-width 8)
         (nelisp-gui-pango--row-input nil)
         (nelisp-gui-pango--region nil)
         (glyphs (vector
                  (emacs-redisplay--make-glyph :char ?日 :width 2)
                  nil
                  (emacs-redisplay--make-glyph :char ?本 :width 2)
                  nil
                  (emacs-redisplay--make-glyph :char ?a :width 1)))
         (row (emacs-redisplay--make-glyph-row
               :glyphs glyphs :used 5 :direction 'left-to-right))
         calls)
    (cl-letf (((symbol-function 'nelisp-gui-pango-run)
               (lambda (&rest args) (push args calls))))
      (nelisp-gui-pango-row nil row 0 0 5))
    (should (= 1 (length calls)))
    (should (equal "日本a" (nth 1 (car calls))))
    (should (= 5 (nth 5 (car calls))))
    (should (= 40 (nth 7 (car calls))))))

(ert-deftest gui-incremental/paint-recovers-a-nil-redisplay-matrix ()
  (let* ((handle (emacs-redisplay--make-handle :id "r21-test"))
         (window (emacs-window-selected-window))
         (matrix (emacs-redisplay--make-glyph-matrix
                  :rows [] :width 80 :height 1 :window window
                  :dirty-set [] :cursor '(0 . 0)))
         (redisplays 0) (allocations 0))
    (cl-letf (((symbol-function 'emacs-redisplay-redisplay-window)
               (lambda (&rest _) (setq redisplays (1+ redisplays)) nil))
              ((symbol-function 'emacs-redisplay--ensure-matrix)
               (lambda (&rest _) (setq allocations (1+ allocations)) matrix)))
      (should (eq matrix
                  (nelisp-gui-pango--redisplay-window-matrix handle window)))
      (should (= redisplays 1))
      (should (= allocations 1))
      (should (equal '(0 . 0)
                     (emacs-redisplay-glyph-matrix-cursor
                      (nelisp-gui-pango--redisplay-window-matrix handle window)))))))

(ert-deftest gui-incremental/viewport-keeps-contained-display-properties-bounded ()
  (with-temp-buffer
    (dotimes (i 20) (insert "visible line\n"))
    (let* ((maximum (point-max))
           (range (emacs-redisplay--viewport-range-around-point
                   (current-buffer) (point-min) maximum 4 3))
           (position (and range (+ (car range) 1))))
      (should range)
      (should (< position (cdr range)))
      (put-text-property position (1+ position) 'display '(height 1.0))
      (should (emacs-redisplay--viewport-range-around-point
               (current-buffer) (point-min) maximum 4 3)))))

(ert-deftest gui-incremental/rendered-rows-recognize-visible-point ()
  (let ((entries '((row 10 20) (row 20 30) (row 30 40))))
    (should (emacs-redisplay--source-entries-contain-point-p entries 20 2))
    (should-not (emacs-redisplay--source-entries-contain-point-p entries 31 2))
    (should-not (emacs-redisplay--source-entries-contain-point-p entries 10 0))))

(ert-deftest gui-incremental/recenter-aligns-hidden-eob-and-partial-lines ()
  (with-temp-buffer
    (insert "heading\nbody\n\n")
    (setq-local buffer-invisibility-spec '((outline . t)))
    (put-text-property 9 (point-max) 'invisible 'outline)
    (should (emacs-redisplay--point-hidden-p (current-buffer) (point-max)))
    (should (= 3 (emacs-redisplay--hidden-eob-tail-rows
                  (current-buffer) (point-max))))
    (should-not (emacs-redisplay--position-at-line-start-p (current-buffer) 2))
    (should (emacs-redisplay--position-at-line-start-p (current-buffer) 9))))

(ert-deftest gui-incremental/eob-viewport-skips-partial-leading-line ()
  (with-temp-buffer
    (insert "one\ntwo\nthree\nfour\nfive\n")
    (let ((maximum (point-max)) range)
      (cl-letf (((symbol-function 'emacs-redisplay--move-by-visible-lines)
                 (lambda (_buffer position count)
                   (cond ((= position 1) 4)
                         ((< count 0) 10)
                         ((= count 1) 15)
                         (t maximum)))))
        (setq range (emacs-redisplay--viewport-range-around-point
                     (current-buffer) 1 maximum 4 2)))
      ;; Position 10 is inside "three"; the recentered viewport begins after
      ;; that partial source line, at the start of "four" (position 15).
      (should (equal range (cons 15 maximum))))))

(ert-deftest gui-incremental/eob-recenter-skips-wrapped-line-tail-at-source-boundary ()
  (with-temp-buffer
    (insert "0123456789abcdefghij\nnext\nlast\n")
    (let ((maximum (point-max)) range)
      (cl-letf (((symbol-function 'emacs-redisplay--move-by-visible-lines)
                 (lambda (_buffer position count)
                   (cond ((= position 1) 6)
                         ((< count 0) 12)
                         (t maximum)))))
        (setq range (emacs-redisplay--viewport-range-around-point
                     (current-buffer) 1 maximum 2 2)))
      (should (= 22 (car range)))
      (should (= maximum (cdr range))))))

(ert-deftest gui-incremental/eob-leading-wrapped-row-advances-to-source-boundary ()
  (with-temp-buffer
    (insert "0123456789abcdefghij\nnext\nlast")
    (let* ((maximum (point-max))
           (entries '((row 12 22) (row 22 27) (row 27 31))))
      (should (= 22 (emacs-redisplay--eob-leading-wrapped-row-start
                     (current-buffer) maximum entries)))
      (should-not (emacs-redisplay--eob-leading-wrapped-row-start
                   (current-buffer) (1- maximum) entries))
      (should-not (emacs-redisplay--eob-leading-wrapped-row-start
                   (current-buffer) maximum (cdr entries))))))

(ert-deftest gui-incremental/invisibility-boundary-uses-property-seekers ()
  (with-temp-buffer
    (insert "abcdefghij")
    (let (calls)
      (cl-letf (((symbol-function 'next-single-property-change)
                 (lambda (position property object limit)
                   (push (list 'next position property object limit) calls) 8))
                ((symbol-function 'previous-single-property-change)
                 (lambda (position property object limit)
                   (push (list 'previous position property object limit) calls) 3))
                ((symbol-function 'next-overlay-change)
                 (lambda (_position) 5))
                ((symbol-function 'previous-overlay-change)
                 (lambda (_position) 6))
                ((symbol-function 'next-char-property-change)
                 (lambda (&rest _) (ert-fail "broad next-property scan used")))
                ((symbol-function 'previous-char-property-change)
                 (lambda (&rest _) (ert-fail "broad previous-property scan used"))))
        (should (= 5 (emacs-redisplay--invisibility-boundary
                      2 (current-buffer) nil 10)))
        (should (= 6 (emacs-redisplay--invisibility-boundary
                      8 (current-buffer) t 1)))
        (should (= 2 (length calls)))))))

(ert-deftest gui-incremental/cursor-only-formats-mode-line-once ()
  (let ((old '((old-mode) (old-header)))
        (new '((new-mode) (new-header)))
        (calls 0))
    (cl-letf (((symbol-function 'emacs-redisplay--mode-line-point-values-equal-p)
               (lambda (&rest _) nil))
              ((symbol-function 'emacs-redisplay--snapshot-line-spans)
               (lambda (&rest _)
                 (setq calls (1+ calls))
                 new)))
      (should (eq new
                  (emacs-redisplay--cursor-only-line-spans
                   nil nil old 80 2 3)))
      (should (= calls 1)))))

(ert-deftest gui-incremental/cursor-only-reuses-point-independent-lines ()
  (with-temp-buffer
    (insert (make-string 1000 ?x))
    (let ((mode-line-format '((:eval (mode-line--minor-modes)) "%p"))
          (old '((saved-mode) (saved-header))))
      (cl-letf (((symbol-function 'emacs-redisplay--snapshot-line-spans)
                 (lambda (&rest _)
                   (ert-fail "point-independent spans should be reused"))))
        (should (eq old
                    (emacs-redisplay--cursor-only-line-spans
                     nil (current-buffer) old 80 2 3)))))))

(ert-deftest gui-incremental/cursor-only-refreshes-dynamic-lines ()
  (with-temp-buffer
    (insert "a\nb\nc")
    (let ((mode-line-format '(:eval (point)))
          (old '((saved-mode) (saved-header)))
          (fresh '((fresh-mode) (fresh-header)))
          (snapshots 0))
      (cl-letf (((symbol-function 'emacs-redisplay--snapshot-line-spans)
                 (lambda (&rest _)
                   (setq snapshots (1+ snapshots))
                   fresh)))
        (should (eq fresh
                    (emacs-redisplay--cursor-only-line-spans
                     nil (current-buffer) old 80 2 5)))
        (should (= snapshots 1))))))

(ert-deftest gui-incremental/mode-line-point-fields-compare-rendered-values ()
  (with-temp-buffer
    (insert "one\ntwo\nthree\n")
    (let ((emacs-redisplay--mode-line-window nil)
          (emacs-redisplay--mode-line-end (point-max))
          (mode-line-format "%p"))
      ;; The rounded percent position is unchanged across these cursor positions.
      (should (emacs-redisplay--mode-line-point-values-equal-p
               nil (current-buffer) 2 6 80))
      ;; The line number changes, so the mode line needs a fresh span walk.
      (let ((mode-line-format "%l"))
        (should-not (emacs-redisplay--mode-line-point-values-equal-p
                     nil (current-buffer) 2 6 80)))
      ;; Arbitrary :eval forms may inspect point and must take the full path.
      (let ((mode-line-format '(:eval (point))))
        (should-not (emacs-redisplay--mode-line-point-values-equal-p
                     nil (current-buffer) 2 6 80)))
      ;; The default front-space and mode delimiters are static evals.  The
      ;; inactive column-number branch must not make the whole mode line dynamic.
      (let ((mode-line-format
             '((:eval (if (display-graphic-p) " " "-"))
               (column-number-mode (:eval (point)))
               "%p"))
            (column-number-mode nil))
        (should (equal '(?p)
                       (emacs-redisplay--mode-line-point-codes
                        mode-line-format (current-buffer))))
        (should (emacs-redisplay--mode-line-point-values-equal-p
                 nil (current-buffer) 2 6 80))
        (let ((column-number-mode t))
          (should-not (emacs-redisplay--mode-line-point-values-equal-p
                       nil (current-buffer) 2 6 80))))
      ;; These default mode-line components use point-independent built-in
      ;; eval forms; only the active %p field should participate in comparison.
      (let ((mode-line-format
             '(mode-line-front-space mode-line-mule-info mode-line-client
               mode-line-window-dedicated mode-line-frame-identification
               mode-line-modes mode-line-end-spaces mode-line-position)))
        (should (equal '(?p)
                       (emacs-redisplay--mode-line-point-codes
                        mode-line-format (current-buffer))))
        ;; The GUI's default minor-mode field is an :eval form that does not
        ;; read point; it must not force a full line-span walk.
        (let ((mode-line-format '((:eval (mode-line--minor-modes)) "%p")))
          (should (equal '(?p)
                         (emacs-redisplay--mode-line-point-codes
                          mode-line-format (current-buffer))))
          (should (emacs-redisplay--mode-line-point-values-equal-p
                   nil (current-buffer) 2 6 80)))))))

(ert-deftest gui-incremental/dynamic-mode-line-point-analysis-is-cached ()
  (with-temp-buffer
    (let ((format '(:eval (point)))
          (calls 0)
          (original (symbol-function 'emacs-redisplay--mode-line-point-codes)))
      (cl-letf (((symbol-function 'emacs-redisplay--mode-line-point-codes)
                 (lambda (&rest args)
                   (setq calls (1+ calls))
                   (apply original args))))
        (should (eq :dynamic
                    (emacs-redisplay--mode-line-point-codes-cached
                     format (current-buffer))))
        (should (eq :dynamic
                    (emacs-redisplay--mode-line-point-codes-cached
                     format (current-buffer))))
        (should (= calls 1))
        ;; A changed format still requires fresh structural analysis.
        (should (equal '(?p)
                       (emacs-redisplay--mode-line-point-codes-cached
                        "%p" (current-buffer))))
        (should (= calls 2))))))

(ert-deftest gui-incremental/plain-mode-line-literal-fast-path-skips-span-walker ()
  (with-temp-buffer
    (insert "literal buffer")
    (let ((window 'test-window) (noninteractive nil)) 
      (cl-letf (((symbol-function 'emacs-window-selected-window)
                 (lambda () window))
                ((symbol-function 'window-live-p)
                 (lambda (candidate) (eq candidate window)))
                ((symbol-function 'emacs-redisplay--ml-spans)
                 (lambda (&rest _) (ert-fail "plain literal used the span walker"))))
        (should (equal "Org"
                       (emacs-redisplay-format-mode-line
                        (copy-sequence "Org") nil window (current-buffer))))))))

(ert-deftest gui-incremental/plain-line-number-format-keeps-mode-line-properties ()
  (with-temp-buffer
    (insert "first\nsecond\nthird")
    (goto-char (point-min))
    (forward-line 1)
    (let ((window 'test-window) (noninteractive nil))
      (cl-letf (((symbol-function 'emacs-window-selected-window)
                 (lambda () window))
                ((symbol-function 'window-live-p)
                 (lambda (candidate) (eq candidate window)))
                ((symbol-function 'emacs-redisplay--ml-line)
                 (lambda (_buffer) 2)))
        (let ((text (emacs-redisplay-format-mode-line
                     "%l" nil window (current-buffer))))
          (should (equal "2" text))
          (should (= 1 (get-text-property 0 'mode-line-elt-no text))))
        (let ((plain (emacs-redisplay-format-mode-line
                      "%l" 1 window (current-buffer))))
          (should (equal "2" plain))
          (should-not (text-properties-at 0 plain)))))))

(defvar minor-mode-alist)
(defvar mode-line-collapse-minor-modes)
(defvar mode-line-minor-mode-keymap)

(ert-deftest gui-incremental/mode-line-minor-mode-eval-skips-empty-hidden-format ()
  (load "bindings" nil t)
  (let ((minor-mode-alist '((r33-test-mode " R33")))
        (mode-line-collapse-minor-modes nil)
        (format-calls 0) result)
    ;; With no collapsed modes, the built-in's nested formatter call only
    ;; proves that its hidden-mode list is empty.
    (cl-letf (((symbol-function 'format-mode-line)
               (lambda (&rest _)
                 (setq format-calls (1+ format-calls)) "")))
      (setq result (emacs-redisplay--ml-eval-known-form
                    '(mode-line--minor-modes))))
    (should (= format-calls 0))
    (should (equal (car result) ""))
    (should (eq (car (cadr result)) :propertize))
    (should-not (nth 2 result))))

(ert-deftest gui-incremental/fontconfig-family-cache-keys-character-and-copies-values ()
  (let ((features (cons 'emacs-font-ffi features))
        (nelisp-gui-pango--fontconfig-family-cache (make-hash-table :test #'equal))
        (match-calls 0))
    (cl-letf (((symbol-function 'require) (lambda (&rest _) t))
              ((symbol-function 'emacs-font-ffi-fontconfig-match)
               (lambda (&rest _)
                 (setq match-calls (1+ match-calls))
                 (list :family "Monospace"))))
      (let ((first (nelisp-gui-pango--fontconfig-family "mono" ?M))
            (second (nelisp-gui-pango--fontconfig-family "mono" ?M)))
        (should (equal first "Monospace"))
        (should (equal second "Monospace"))
        (should-not (eq first second))
        (should (= match-calls 1)))
      (nelisp-gui-pango--fontconfig-family "mono" ?W)
      (should (= match-calls 2)))))

(ert-deftest gui-incremental/pango-caches-window-font-height-by-face-inputs ()
  (let ((nelisp-gui-pango--window-font-height-cache
         (make-hash-table :test #'eq))
        (window (selected-window))
        (calls 0))
    (cl-letf (((symbol-function 'nelisp-gui-pango--gui-frame-p) (lambda (_frame) t)))
      (let ((original (lambda (&rest _)
                        (setq calls (1+ calls)) 28)))
        (should (= 28 (nelisp-gui-pango--window-font-height-cached
                       original nil 'mode-line)))
        (should (= 28 (nelisp-gui-pango--window-font-height-cached
                       original nil 'mode-line)))
        (should (= 1 calls))
        (nelisp-gui-pango--clear-window-font-height-cache)
        (should (= 28 (nelisp-gui-pango--window-font-height-cached
                       original nil 'mode-line)))
        (should (= 2 calls))
        (should (= 28 (nelisp-gui-pango--window-font-height-cached
                       original nil 'default)))
        (should (= 3 calls))))))

(ert-deftest gui-incremental/font-info-vector-caches-pango-metrics-defensively ()
  (let ((nelisp-gui-pango--font-info-cache (make-hash-table :test #'equal))
        (metric-calls 0))
    (cl-letf (((symbol-function 'nelisp-gui-pango--fontconfig-family)
               (lambda (family &optional _) family))
              ((symbol-function 'nelisp-gui-pango--layout-font-metrics)
               (lambda (&rest _)
                 (setq metric-calls (1+ metric-calls))
                 '(8 16 12 "monospace"))))
      (let* ((first (nelisp-gui-pango--font-info-vector
                     "-*-monospace" "monospace" 13.0 400 0))
             (second (nelisp-gui-pango--font-info-vector
                      "-*-monospace" "monospace" 13.0 400 0)))
        (should (= metric-calls 1))
        (should-not (eq first second))
        (aset first 0 "mutated")
        (aset (aref first 0) 0 ?X)
        (setcar (aref first 13) 'mutated)
        (should (equal (aref second 0) "-*-monospace"))
        (should (equal (car (aref second 13)) 'opentype))
        (nelisp-gui-pango--font-info-vector
         "-*-monospace" "monospace" 14.0 400 0)
        (should (= metric-calls 2))))))

(ert-deftest gui-incremental/mode-line-line-cache-tracks-nearby-positions-and-edits ()
  (with-temp-buffer
    (insert "a\nb\nc")
    (let ((emacs-redisplay--mode-line-window nil))
      (goto-char 5)
      (should (= 3 (emacs-redisplay--ml-line (current-buffer))))
      (goto-char 3)
      (should (= 2 (emacs-redisplay--ml-line (current-buffer))))
      ;; An insertion before the cached point shifts its line index locally.
      (goto-char 5)
      (insert "\n")
      (goto-char 6)
      (should (= 4 (emacs-redisplay--ml-line (current-buffer))))
      ;; Removing that newline must update the cached point and line again.
      (goto-char 5)
      (delete-char 1)
      (goto-char 5)
      (should (= 3 (emacs-redisplay--ml-line (current-buffer)))))))

(ert-deftest gui-incremental/vertical-motion-uses-painted-row-glyphs ()
  (with-temp-buffer
    (insert "abc\ndef")
    (goto-char 4)
    (let* ((window (emacs-window-selected-window))
           (handle (emacs-redisplay--make-handle :id "r22-motion" :alive-p t))
           (row0 (emacs-redisplay--make-glyph-row
                  :glyphs (vector (emacs-redisplay--make-glyph :char ?a :buf-pos 1)
                                  (emacs-redisplay--make-glyph :char ?b :buf-pos 2)
                                  (emacs-redisplay--make-glyph :char ?c :buf-pos 3))
                  :used 3 :start-pos 1 :end-pos 5))
           (row1 (emacs-redisplay--make-glyph-row
                  :glyphs (vector (emacs-redisplay--make-glyph :char ?d :buf-pos 5)
                                  (emacs-redisplay--make-glyph :char ?e :buf-pos 6)
                                  (emacs-redisplay--make-glyph :char ?f :buf-pos 7))
                  :used 3 :start-pos 5 :end-pos 8))
           (matrix (emacs-redisplay--make-glyph-matrix
                    :rows (vector row0 row1) :width 3 :height 2 :window window)))
      (let ((nelisp-gui-frontend--redisplay handle))
        (cl-letf (((symbol-function 'emacs-redisplay--get-matrix)
                   (lambda (&rest _args) matrix)))
          (should (= 1 (emacs-redisplay-move-point-vertically 1 1)))
          (should (= 6 (point))))))))

(ert-deftest gui-incremental/previous-line-uses-display-matrix-motion-for-standard-gui-buffer ()
  (with-temp-buffer
    (insert "one\ntwo\n")
    (goto-char (point-max))
    (let ((noninteractive t) (goal-column nil) (last-command nil) motion)
      (cl-letf (((symbol-function 'emacs-redisplay-move-point-vertically)
                 (lambda (column count)
                   (setq motion (cons column count))
                   (goto-char 5)
                   count))
                ((symbol-function 'vertical-motion)
                 (lambda (&rest _args) (ert-fail "full-buffer vertical-motion fallback used")))
                ((symbol-function 'nelisp-gui-frontend--paint) #'ignore))
        (emacs-edit-next-line -1)
        (should (equal motion '(0 . -1)))
        (should (= (point) 5))))))

(ert-deftest gui-incremental/previous-line-keeps-visible-hidden-boundary ()
  (with-temp-buffer
    (insert "visible\nhidden\n")
    (setq-local buffer-invisibility-spec '((outline . t)))
    (put-text-property 9 (point-max) 'invisible 'outline)
    (goto-char (point-max))
    (let ((noninteractive t) (goal-column nil) (last-command nil))
      (cl-letf (((symbol-function 'emacs-redisplay-move-point-vertically)
                 (lambda (&rest _args) nil))
                ((symbol-function 'vertical-motion)
                 (lambda (_arg) (goto-char 8) -1))
                ((symbol-function 'nelisp-gui-frontend--paint) #'ignore))
        (emacs-edit-next-line -1)
        (should (= (point) 8))
        (should-not (emacs-redisplay--point-hidden-p (current-buffer) (point)))))))

(ert-deftest gui-incremental/previous-line-keeps-newline-at-hidden-eob ()
  (with-temp-buffer
    (insert "one\ntwo\n")
    (setq-local buffer-invisibility-spec '((outline . t)))
    (put-text-property 8 (point-max) 'invisible 'outline)
    (goto-char (point-max))
    (let ((noninteractive t) (goal-column nil) (last-command nil))
      (cl-letf (((symbol-function 'emacs-redisplay-move-point-vertically)
                 (lambda (&rest _args) nil))
                ((symbol-function 'vertical-motion)
                 (lambda (_arg) (goto-char 4) -1))
                ((symbol-function 'nelisp-gui-frontend--paint) #'ignore))
        (emacs-edit-next-line -1)
        ;; GNU's hidden-EOB vertical motion leaves point before the newline
        ;; which terminates the final visible line.
        (should (= (point) 4))
        (should-not (emacs-redisplay--point-hidden-p (current-buffer) (point)))))))

(ert-deftest gui-incremental/frame-pixels-resize-keeps-logical-grid-and-minibuffer ()
  (let ((emacs-frame--registry (copy-sequence emacs-frame--registry))
        (emacs-frame--id-counter emacs-frame--id-counter)
        (emacs-frame--backend-dispatch nil))
   (let* ((frame (emacs-frame-make-frame '((width . 80) (height . 36))))
          (layout-args nil))
    (setf (emacs-frame-backend frame) 'xcb)
    (emacs-frame-pixels-install frame 10 18 #'ignore)
    (emacs-frame-set-frame-parameter frame 'menu-bar-lines 1)
    (emacs-frame-set-frame-parameter frame 'menu-bar-pixel-height 27)
    (cl-letf (((symbol-function 'emacs-window-layout-frame)
               (lambda (&rest args) (setq layout-args args))))
      (should (equal '(80 . 36)
                     (emacs-frame-pixels-resize frame 800 675 30)))
      (should (equal '(80 30 2 1 800 10) layout-args))
      (should (= 80 (emacs-frame-frame-width frame)))
      (should (= 36 (emacs-frame-frame-height frame)))
      (should (= 800 (emacs-frame-frame-pixel-width frame)))
      (should (= 648 (emacs-frame-frame-pixel-height frame)))
      (should (equal '(100 25 2 1 1000 10)
                     (progn
                       (emacs-frame-pixels-resize frame 1000 567 25)
                       layout-args)))
      (should (equal '(120 34 2 1 1200 10)
                     (progn
                       (emacs-frame-pixels-resize frame 1200 747 34)
                       layout-args)))))))

(ert-deftest gui-incremental/public-frame-size-queries-follow-native-twin ()
  (let ((emacs-frame--registry (copy-sequence emacs-frame--registry))
        (emacs-frame--native-twins (copy-tree emacs-frame--native-twins))
        (emacs-frame--backend-dispatch nil)
        (emacs-frame-builtins--native-frame-parameters nil)
        (emacs-frame-builtins--native-frame-parameter nil))
    (let* ((shared (emacs-frame-make-frame '((width . 80) (height . 36))))
           (native (list 'r21-native-frame)))
      (emacs-frame-register-native-twin shared native)
      (emacs-frame-pixels-install shared 10 18 #'ignore)
      (setf (emacs-frame-backend shared) 'xcb)
      (emacs-frame-set-frame-parameter shared 'menu-bar-lines 1)
      (emacs-frame-set-frame-parameter shared 'tool-bar-lines 1)
      (emacs-frame-set-frame-size shared 100 30)
      (emacs-frame-set-frame-position shared 40 30)
      (setf (emacs-frame-pixel-width shared) 1000
            (emacs-frame-pixel-height shared) 540)
      (should (= 100 (emacs-frame-builtins--public-frame-width native)))
      (should (= 30 (emacs-frame-builtins--public-frame-height native)))
      (should (= 1000 (emacs-frame-builtins--public-frame-pixel-width native)))
      (should (= 540 (emacs-frame-builtins--public-frame-pixel-height native)))
      (should (= 100 (emacs-frame-builtins--public-frame-parameter native 'width)))
      (should (= 40 (emacs-frame-builtins--public-frame-parameter native 'left)))
      (should (= 30 (emacs-frame-builtins--public-frame-parameter native 'top)))
      (should (= 1 (emacs-frame-builtins--public-frame-parameter native 'menu-bar-lines)))
      (should (= 1 (emacs-frame-builtins--public-frame-parameter native 'tool-bar-lines)))
      (should-not (emacs-frame-builtins--public-frame-parameter native 'pixel-width))
      (should-not (emacs-frame-builtins--public-frame-parameter native 'pixel-height))
      (let ((parameters (emacs-frame-builtins--public-frame-parameters native)))
        (dolist (entry '((width . 100) (height . 30) (left . 40) (top . 30)
                         (menu-bar-lines . 1) (tool-bar-lines . 1)))
          (should (equal (cdr entry) (cdr (assq (car entry) parameters)))))
        (should-not (cdr (assq 'pixel-width parameters)))
        (should-not (cdr (assq 'pixel-height parameters)))))))

(ert-deftest gui-incremental/frame-size-setters-resize-shared-record ()
  (let ((emacs-frame--registry (copy-sequence emacs-frame--registry))
        (emacs-frame--id-counter emacs-frame--id-counter)
        (emacs-frame--backend-dispatch nil))
   (let ((frame (emacs-frame-make-frame '((width . 80) (height . 36)))) calls
         (noninteractive nil))
    (setf (emacs-frame-backend frame) 'xcb)
    (cl-letf (((symbol-function 'nelisp-gui-frontend--resize-frame)
               (lambda (target)
                 (push (list (emacs-frame-frame-width target)
                             (emacs-frame-frame-height target)) calls))))
      (nelisp-gui-frontend--set-frame-size frame 100 30)
      (nelisp-gui-frontend--set-frame-width frame 120)
      (nelisp-gui-frontend--set-frame-height frame 40)
      (should (equal '(120 . 40)
                     (cons (emacs-frame-frame-width frame)
                           (emacs-frame-frame-height frame))))
      (should (equal '((120 40) (120 30) (100 30)) calls))))))

(ert-deftest gui-incremental/mini-window-exit-restores-gui-default-rows ()
  (let ((emacs-frame--registry (copy-sequence emacs-frame--registry))
        (emacs-frame--id-counter emacs-frame--id-counter)
        (emacs-frame--backend-dispatch nil))
    (let ((frame (emacs-frame-make-frame '((width . 80) (height . 36)))) calls)
      (setf (emacs-frame-backend frame) 'xcb)
      (cl-letf (((symbol-function 'emacs-frame-selected-frame)
                 (lambda () frame)))
        (let ((original (lambda (requested force-one)
                          (push (list requested force-one) calls))))
          (nelisp-gui-frontend--resize-mini-window-around original 1 t)
          (emacs-frame-set-frame-size frame 80 30)
          (nelisp-gui-frontend--resize-mini-window-around original 1 t)
          (emacs-frame-set-frame-size frame 80 40)
          (nelisp-gui-frontend--resize-mini-window-around original 1 t)
          (should (equal '((1 nil) (1 nil) (1 nil)) (nreverse calls))))))))

(ert-deftest gui-incremental/initial-tool-bar-mode-matches-gui-default ()
  (let ((emacs-frame--registry (copy-sequence emacs-frame--registry))
        (emacs-frame--id-counter emacs-frame--id-counter)
        (emacs-frame--backend-dispatch nil)
        (tool-bar-mode t)
        (initial-frame-alist nil)
        (default-frame-alist nil)
        (nelisp-gui-frontend--suppress-initial-tool-bar-mode nil))
    (let ((frame (emacs-frame-make-frame '((width . 80) (height . 36)))))
      (setf (emacs-frame-backend frame) 'xcb)
      (cl-letf (((symbol-function 'emacs-frame-selected-frame)
                 (lambda () frame))
                ((symbol-function 'nelisp-gui-frontend--sync-menu-bar-layout)
                 (lambda (&optional _) nil))
                ((symbol-function 'nelisp-gui-toolbar-pixel-height)
                 (lambda () 41)))
        (nelisp-gui-frontend--tool-bar-mode-changed)
        (should (= 1 (emacs-frame-tool-bar-lines frame)))
        (should-not nelisp-gui-frontend--suppress-initial-tool-bar-mode)
        (let ((initial-frame-alist '((tool-bar-lines . 0))))
          (nelisp-gui-frontend--tool-bar-mode-changed)
          (should (= 0 (emacs-frame-tool-bar-lines frame))))))))

(ert-deftest gui-incremental/bulk-frame-parameters-resize-and-move-shared-frame ()
  (let ((emacs-frame--registry (copy-sequence emacs-frame--registry))
        (emacs-frame--id-counter emacs-frame--id-counter)
        (emacs-frame--backend-dispatch nil)
        (noninteractive nil)
        calls)
    (let ((frame (emacs-frame-make-frame '((width . 80) (height . 36)))))
      (setf (emacs-frame-backend frame) 'xcb)
      (cl-letf (((symbol-function 'nelisp-gui-frontend--resize-frame)
                 (lambda (target)
                   (push (list (emacs-frame-frame-width target)
                               (emacs-frame-frame-height target)
                               (emacs-frame-left target) (emacs-frame-top target))
                         calls))))
        (advice-add 'emacs-frame-modify-frame-parameters :after
                    #'nelisp-gui-frontend--frame-parameters-changed)
        (unwind-protect
            (nelisp-gui-frontend--modify-frame-parameters
             frame '((width . 120) (height . 40) (left . 50) (top . 30)))
          (advice-remove 'emacs-frame-modify-frame-parameters
                         #'nelisp-gui-frontend--frame-parameters-changed))
        (should (equal '(120 40 50 30) (car calls)))
        (should (= 120 (emacs-frame-frame-width frame)))
        (should (= 40 (emacs-frame-frame-height frame)))
        (should (= 50 (emacs-frame-left frame)))
        (should (= 30 (emacs-frame-top frame)))))))

(ert-deftest gui-incremental/xcb-resize-realizes-size-position-and-layout ()
  (let ((emacs-frame--registry (copy-sequence emacs-frame--registry))
        (emacs-frame--id-counter emacs-frame--id-counter)
        (emacs-frame--backend-dispatch nil))
   (let* ((frame (emacs-frame-make-frame '((width . 80) (height . 36))))
         (nelisp-gui-frontend--xcb 'r21-xcb)
         (nelisp-gui-frontend--renderer [r21-surface])
         (nelisp-gui-frontend--paint-needed nil)
         (nelisp-gui-pango-force-paint nil)
         (events nil) (layout nil))
    (setf (emacs-frame-backend frame) 'xcb)
    (emacs-frame-pixels-install frame 10 18 #'ignore)
    (emacs-frame-set-frame-size frame 80 36)
    (emacs-frame-set-frame-position frame 40 30)
    (emacs-frame-set-frame-parameter frame 'menu-bar-lines 1)
    (emacs-frame-set-frame-parameter frame 'menu-bar-pixel-height 27)
    (cl-letf (((symbol-function 'emacs-window-layout-frame)
               (lambda (&rest args) (setq layout args)))
              ((symbol-function 'nelisp-gui-xcb-resize-width)
               (lambda (_connection width) (push (cons 'width width) events)))
              ((symbol-function 'nelisp-gui-xcb-resize-height)
               (lambda (_connection height) (push (cons 'height height) events)))
              ((symbol-function 'nelisp-gui-xcb-set-position)
               (lambda (_connection left top)
                 (push (list 'position left top) events)))
              ((symbol-function 'nelisp-gui-xcb-call)
               (lambda (name _signature _surface width height)
                 (push (list name width height) events) 0)))
      (nelisp-gui-frontend--resize-frame frame)
      (should (equal '(width . 800) (assq 'width events)))
      (should (equal '(height . 675) (assq 'height events)))
      (should (member '(position 40 30) events))
      (should (equal '(80 36 2 1 800 10) layout))
      (should (equal '(80 . 36) (cons (emacs-frame-frame-width frame)
                                       (emacs-frame-frame-height frame))))
      (should nelisp-gui-frontend--paint-needed)
      (should nelisp-gui-pango-force-paint)))))

(ert-deftest gui-incremental/window-tree-lines-keep-the-frame-text-grid ()
  "Menu and tool bar pixels stay outside the logical text-grid allocation."
  (let ((emacs-frame--registry (copy-sequence emacs-frame--registry))
        (emacs-frame--id-counter emacs-frame--id-counter))
    (let ((frame (emacs-frame-make-frame '((width . 80) (height . 36)))))
      (setf (emacs-frame-backend frame) 'xcb
            (emacs-frame-tool-bar-lines frame) 1
            (emacs-frame-tool-bar-pixel-height frame) 41)
      (emacs-frame-pixels-install frame 10 18 #'ignore)
      (emacs-frame-set-frame-parameter frame 'menu-bar-lines 1)
      (emacs-frame-set-frame-parameter frame 'menu-bar-pixel-height 27)
      (should (= 36 (nelisp-gui-frontend--window-tree-lines 36 frame)))
      (should (= 36 (nelisp-gui-frontend--window-tree-lines-for-pixel-height
                     frame 716)))
      (should (= 30 (nelisp-gui-frontend--window-tree-lines-for-pixel-height
                     frame 608)))
      (setf (emacs-frame-tool-bar-pixel-height frame) 0)
      (should (= 36 (nelisp-gui-frontend--window-tree-lines 36 frame)))
      (setf (emacs-frame-menu-bar-lines frame) 0
            (emacs-frame-tool-bar-lines frame) 1
            (emacs-frame-tool-bar-pixel-height frame) 41)
      (should (= 36 (nelisp-gui-frontend--window-tree-lines 36 frame)))
      (setf (emacs-frame-menu-bar-lines frame) 0
            (emacs-frame-tool-bar-lines frame) 0
            (emacs-frame-tool-bar-pixel-height frame) 0)
      (should (= 36 (nelisp-gui-frontend--window-tree-lines 36 frame)))
      (should (= 30 (nelisp-gui-frontend--window-tree-lines 30 frame))))))

(ert-deftest gui-incremental/native-resize-events-ignore-stale-intermediate-sizes ()
  (let ((emacs-frame--registry (copy-sequence emacs-frame--registry))
        (emacs-frame--id-counter emacs-frame--id-counter)
        (nelisp-gui-frontend--pending-native-resize nil))
    (let ((frame (emacs-frame-make-frame '((width . 80) (height . 36)))))
      (setf (emacs-frame-backend frame) 'xcb
            (emacs-frame-tool-bar-lines frame) 1
            (emacs-frame-tool-bar-pixel-height frame) 41)
      (emacs-frame-pixels-install frame 10 18 #'ignore)
      (emacs-frame-set-frame-parameter frame 'menu-bar-lines 1)
      (emacs-frame-set-frame-parameter frame 'menu-bar-pixel-height 27)
      (nelisp-gui-frontend--remember-native-resize 800 716)
      (should (eq 'stale
                  (nelisp-gui-frontend--native-resize-event-action frame 800 675)))
      (should (eq 'matched
                  (nelisp-gui-frontend--native-resize-event-action frame 800 716)))
      (should-not nelisp-gui-frontend--pending-native-resize)
      (should (eq 'external
                  (nelisp-gui-frontend--native-resize-event-action frame 800 675))))))

(ert-deftest gui-incremental/xcb-configure-keeps-gtk-window-tree-allocation ()
  (let ((emacs-frame--registry (copy-sequence emacs-frame--registry))
        (emacs-frame--id-counter emacs-frame--id-counter))
    (let ((frame (emacs-frame-make-frame '((width . 80) (height . 36)))))
      (setf (emacs-frame-backend frame) 'xcb
            (emacs-frame-tool-bar-lines frame) 1
            (emacs-frame-tool-bar-pixel-height frame) 41)
      (emacs-frame-pixels-install frame 10 18 #'ignore)
      (emacs-frame-set-frame-parameter frame 'menu-bar-lines 1)
      (emacs-frame-set-frame-parameter frame 'menu-bar-pixel-height 27)
      (should (nelisp-gui-frontend--native-size-matches-frame-p frame 800 716))
      (should-not (nelisp-gui-frontend--native-size-matches-frame-p frame 800 675))
      (should (= 36 (nelisp-gui-frontend--window-tree-lines-for-pixel-height
                     frame 716)))
      (should (= 33 (nelisp-gui-frontend--window-tree-lines-for-pixel-height
                     frame 675)))
      (setf (emacs-frame-tool-bar-pixel-height frame) 0)
      (should (= 36 (nelisp-gui-frontend--window-tree-lines-for-pixel-height
                     frame 675))))))

(ert-deftest gui-incremental/delayed-initial-toolbar-realizes-and-resizes ()
  (let ((emacs-frame--registry (copy-sequence emacs-frame--registry))
        (emacs-frame--id-counter emacs-frame--id-counter)
        (nelisp-gui-frontend--xcb 'r21-xcb)
        (nelisp-gui-frontend--renderer [r21-surface])
        (calls nil))
    (let ((frame (emacs-frame-make-frame '((width . 80) (height . 36)))))
      (setf (emacs-frame-backend frame) 'xcb
            (emacs-frame-tool-bar-lines frame) 1
            (emacs-frame-tool-bar-pixel-height frame) 0)
      (cl-letf (((symbol-function 'nelisp-gui-toolbar-pixel-height)
                 (lambda () 41))
                ((symbol-function 'nelisp-gui-frontend--resize-frame)
                 (lambda (target) (push target calls))))
        (nelisp-gui-frontend--realize-initial-toolbar frame)
        (should (= 41 (emacs-frame-tool-bar-pixel-height frame)))
        (should (equal (list frame) calls))
        (nelisp-gui-frontend--realize-initial-toolbar frame)
        (should (equal (list frame) calls))))))

(ert-deftest gui-incremental/initial-toolbar-pixels-match-gnu-default-frame ()
  "An unconfigured GNU -Q toolbar has no extra initial X height."
  (let ((emacs-frame--registry (copy-sequence emacs-frame--registry))
        (emacs-frame--id-counter emacs-frame--id-counter))
    (let ((frame (emacs-frame-make-frame '((width . 80) (height . 36)))))
      (setf (emacs-frame-backend frame) 'xcb
            (emacs-frame-tool-bar-lines frame) 1)
      (cl-letf (((symbol-function 'nelisp-gui-toolbar-pixel-height)
                 (lambda () 41)))
        (let ((nelisp-gui-frontend--suppress-initial-toolbar-layout t))
          (should (= 0 (nelisp-gui-frontend--toolbar-pixel-height frame))))
        (let ((nelisp-gui-frontend--suppress-initial-toolbar-layout nil))
          (should (= 41 (nelisp-gui-frontend--toolbar-pixel-height frame))))))))

(ert-deftest gui-incremental/initial-frame-size-and-position-honor-alist-precedence ()
  (let ((default-frame-alist '((width . 120) (height . 40) (left . 20) (top . 30)))
        (initial-frame-alist '((width . 100) (height . 32) (left . 50))))
    (should (equal '(100 . 32) (nelisp-gui-frontend--initial-text-size)))
    (should (equal '(50 . 30) (nelisp-gui-frontend--initial-frame-position)))))

(ert-deftest gui-incremental/echo-resize-nil-truncates-and-combining-marks-wrap-with-base ()
  (let ((nelisp-gui-pango-cell-width 8))
    (should (equal '("abcd")
                   (nelisp-gui-pango--echo-display-rows
                    "abcdefgh" 4 1 nil)))
    (should (equal '("abcd" "efgh")
                   (nelisp-gui-pango--echo-display-rows
                    "abcdefgh" 4 2 t)))
    (should (equal '("á" "b")
                   (nelisp-gui-pango--echo-display-rows
                    "áb" 1 2 t)))))

(ert-deftest gui-incremental/tall-minibuffer-wrap-disables-pango-truncation ()
  (let ((window (emacs-window--make-leaf nil 80 2))
        (nelisp-gui-frontend--xcb t)
        (resize-mini-windows 'grow-only)
        (emacs-redisplay-truncate-lines t))
    (emacs-window-set-window-parameter window 'minibuffer t)
    (should-not (nelisp-gui-pango--window-truncate-lines-p window nil))
    (let ((resize-mini-windows nil))
      (should (nelisp-gui-pango--window-truncate-lines-p window nil)))))

(ert-deftest gui-incremental/mini-preflight-reserves-hidden-fringe-continuation ()
  (let ((nelisp-gui-pango-right-fringe 0)
        (emacs-redisplay--pixel-cell-width 8)
        (max-mini-window-height 10))
    (cl-letf (((symbol-function 'nelisp-gui-pango--special-glyph-pixel-width)
               (lambda (_) 4)))
      (let ((capacity
             (nelisp-gui-pango--pixel-row-capacity 80 nil nil)))
        ;; The continuation marker's measured 4-pixel advance is the reserve.
        (should (= 76 capacity))
        (cl-letf (((symbol-function 'emacs-redisplay--measure-pixel-font)
                   (lambda (&rest _) (cons 8 'default))))
          (should (= 2
                     (emacs-redisplay-mini-required-lines
                      (make-string 10 ?a) 10 20 capacity)))
          (should (= 3
                     (emacs-redisplay-mini-required-lines
                      (make-string 19 ?a) 10 20 capacity)))))
      (should (= 80 (nelisp-gui-pango--pixel-row-capacity 80 t nil)))
      (should (= 80 (nelisp-gui-pango--pixel-row-capacity 80 nil t)))
      (should (= 80
                 (nelisp-gui-pango--mini-preflight-pixel-width
                  80 nil t nil))))))

(ert-deftest gui-incremental/mini-preflight-skips-an-unchanged-one-line-mini-window ()
  (should-not (nelisp-gui-pango--mini-resize-needed-p nil nil 1))
  (should (nelisp-gui-pango--mini-resize-needed-p t nil 1))
  (should (nelisp-gui-pango--mini-resize-needed-p nil "prompt" 1))
  (should (nelisp-gui-pango--mini-resize-needed-p nil nil 2)))

(defun nelisp-gui-test--rects-match-bitmap-p (bitmap rects x y width height)
  "Whether RECTS exactly cover the visible bitmap pixels within the clip."
  (let* ((origin-x (+ x (/ (- width 8) 2)))
         (origin-y (+ y (/ (- height 8) 2)))
         expected actual)
    (dotimes (row height)
      (dotimes (column width)
        (let* ((pixel-x (+ x column))
               (pixel-y (+ y row))
               (bitmap-row (- pixel-y origin-y))
               (bitmap-column (- pixel-x origin-x)))
          (when (cl-some (lambda (rect)
                           (and (<= (nth 0 rect) pixel-x)
                                (< pixel-x (+ (nth 0 rect) (nth 2 rect)))
                                (<= (nth 1 rect) pixel-y)
                                (< pixel-y (+ (nth 1 rect) (nth 3 rect)))))
                         rects)
            (push (cons pixel-x pixel-y) actual))
          (when (and (<= 0 bitmap-row) (< bitmap-row 8)
                     (<= 0 bitmap-column) (< bitmap-column 8)
                     (/= 0 (logand (aref bitmap bitmap-row)
                                   (lsh 1 (- 7 bitmap-column)))))
            (push (cons pixel-x pixel-y) expected)))))
    (equal expected actual)))

(ert-deftest gui-incremental/pango-right-curly-continuation-bitmap-and-boundary ()
  (let ((b (generate-new-buffer " *continuation-bitmap*")) rects fills)
    (unwind-protect
        (progn
          (with-current-buffer b (insert "abc\ndef"))
          (let ((row (emacs-redisplay--make-glyph-row :start-pos 1 :end-pos 4))
                (continued (emacs-redisplay--make-glyph-row :start-pos 4 :end-pos 7
                                                            :continuation-p t))
                (after-newline (emacs-redisplay--make-glyph-row :start-pos 1 :end-pos 5)))
            (should (nelisp-gui-pango--continuation-row-p b row continued))
            (should-not (nelisp-gui-pango--continuation-row-p 'not-a-buffer row continued))
            (should-not (nelisp-gui-pango--continuation-row-p b after-newline continued)))
          (should (equal nelisp-gui-pango--right-curly-bitmap
                         [#x3c #x3e #x03 #x27 #x3f #x3e #x3c #x3e]))
          (cl-letf (((symbol-function 'nelisp-gui-pango--face-color)
                     (lambda (&rest _) '(0 0 0)))
                    ((symbol-function 'nelisp-gui-pango--source) (lambda (&rest _) nil))
                    ((symbol-function 'nelisp-gui-pango--rect)
                     (lambda (_r x y w h) (push (list x y w h) rects)))
                    ((symbol-function 'nelisp-gui-xcb-call)
                     (lambda (name &rest _)
                       (when (equal name "cairo_fill") (setq fills (1+ (or fills 0)))) 0)))
            (nelisp-gui-pango--paint-right-curly [0 42] 10 20 8 8 nil)
            (should (= (length rects) 9))
            (should (= fills 1))
            (should (nelisp-gui-test--rects-match-bitmap-p
                     nelisp-gui-pango--right-curly-bitmap rects 10 20 8 8))
            (setq rects nil)
            (nelisp-gui-pango--paint-right-curly [0 42] 10 20 4 5 nil)
            (should rects)
            (dolist (rect rects)
              (should (and (<= 10 (nth 0 rect)) (< (nth 0 rect) 14)
                           (<= 20 (nth 1 rect)) (< (nth 1 rect) 25))))))
      (kill-buffer b))))

(ert-deftest gui-incremental/pango-left-curly-continuation-bitmap ()
  (let (rects fills)
    (should (equal nelisp-gui-pango--left-curly-bitmap
                   [#x3c #x7c #xc0 #xe4 #xfc #x7c #x3c #x7c]))
    (cl-letf (((symbol-function 'nelisp-gui-pango--face-color)
               (lambda (&rest _) '(0 0 0)))
              ((symbol-function 'nelisp-gui-pango--source) (lambda (&rest _) nil))
              ((symbol-function 'nelisp-gui-pango--rect)
               (lambda (_r x y w h) (push (list x y w h) rects)))
              ((symbol-function 'nelisp-gui-xcb-call)
               (lambda (name &rest _)
                 (when (equal name "cairo_fill") (setq fills (1+ (or fills 0)))) 0)))
      (nelisp-gui-pango--paint-left-curly [0 42] 10 20 8 8 nil)
      (should (= (length rects) 9))
      (should (= fills 1))
      (should (nelisp-gui-test--rects-match-bitmap-p
               nelisp-gui-pango--left-curly-bitmap rects 10 20 8 8)))))

(ert-deftest gui-incremental/pango-native-truncation-bitmaps ()
  "The native truncation painters use GNU's centered, clipped 8 by 8 marks."
  (let (rects fills)
    (should (equal nelisp-gui-pango--right-truncation-bitmap
                   [#x18 #x0c #x06 #x3f #x3f #x06 #x0c #x18]))
    (should (equal nelisp-gui-pango--left-truncation-bitmap
                   [#x18 #x30 #x60 #xfc #xfc #x60 #x30 #x18]))
    (cl-letf (((symbol-function 'nelisp-gui-pango--face-color)
               (lambda (&rest _) '(0 0 0)))
              ((symbol-function 'nelisp-gui-pango--source) (lambda (&rest _) nil))
              ((symbol-function 'nelisp-gui-pango--rect)
               (lambda (_r x y w h) (push (list x y w h) rects)))
              ((symbol-function 'nelisp-gui-xcb-call)
               (lambda (name &rest _)
                 (when (equal name "cairo_fill") (setq fills (1+ (or fills 0)))) 0)))
      (nelisp-gui-pango--paint-right-truncation [0 42] 10 20 8 8 nil)
    (should (= (length rects) 8))
      (should (= fills 1))
      (should (nelisp-gui-test--rects-match-bitmap-p
               nelisp-gui-pango--right-truncation-bitmap rects 10 20 8 8))
      (setq rects nil)
      (nelisp-gui-pango--paint-left-truncation [0 42] 10 20 8 8 nil)
      (should (= (length rects) 8))
      (should (nelisp-gui-test--rects-match-bitmap-p
               nelisp-gui-pango--left-truncation-bitmap rects 10 20 8 8))
      (setq rects nil)
      (nelisp-gui-pango--paint-left-truncation [0 42] 10 20 5 6 nil)
      (should rects)
      (dolist (rect rects)
        (should (and (<= 10 (nth 0 rect)) (< (nth 0 rect) 15)
                     (<= 20 (nth 1 rect)) (< (nth 1 rect) 26)))))))

(ert-deftest gui-incremental/pango-truncation-side-respects-buffer-map ()
  "Logical flags use the matching fringe side and the buffer's map entry."
  (let ((left-row (emacs-redisplay--make-glyph-row :left-truncated-p t))
        (right-row (emacs-redisplay--make-glyph-row :right-truncated-p t))
        (both-row (emacs-redisplay--make-glyph-row
                   :left-truncated-p t :right-truncated-p t))
        (rtl-end-row (emacs-redisplay--make-glyph-row
                      :direction 'right-to-left :right-truncated-p t))
        (mapping '((truncation left-arrow right-arrow))))
    (should (equal '(left) (nelisp-gui-pango--truncation-indicator-side
                            left-row mapping 8 8)))
    (should (equal '(right) (nelisp-gui-pango--truncation-indicator-side
                             right-row mapping 8 8)))
    (should (equal '(left right)
                   (nelisp-gui-pango--truncation-indicator-side both-row mapping 8 8)))
    (should (equal '(left) (nelisp-gui-pango--truncation-indicator-side
                            rtl-end-row mapping 8 8)))
    (should-not (nelisp-gui-pango--truncation-indicator-side
                 rtl-end-row mapping 0 8))
    ;; A buffer-local nil suppresses only its own logical side.
    (should-not (nelisp-gui-pango--truncation-indicator-side
                 left-row '((truncation nil right-arrow)) 8 0))
    (should-not (nelisp-gui-pango--truncation-indicator-side
                 rtl-end-row '((truncation nil right-arrow)) 8 0))
    (should (equal '(right) (nelisp-gui-pango--truncation-indicator-side
                             right-row '((truncation nil right-arrow)) 0 8)))
    (should (equal '(right)
                   (nelisp-gui-pango--truncation-indicator-side
                    both-row '((truncation nil right-arrow)) 8 8)))
    (should (equal '(left)
                   (nelisp-gui-pango--truncation-indicator-side
                    both-row '((truncation left-arrow nil)) 8 8)))))

(defmacro gui-incremental--world (&rest body)
  `(let ((nelisp-ec--buffers nil) (nelisp-ec--current-buffer nil)
         (emacs-window--id-counter 0) (emacs-window--root nil) (emacs-window--selected nil)
         (emacs-redisplay-paint-mode-line-p nil))
     ,@body))

(ert-deftest gui-incremental/source-lines-reuse-and-lazy-positions ()
  (gui-incremental--world
   (let* ((b (nelisp-ec-generate-new-buffer "incremental"))
          (nelisp-ec--current-buffer b)
          (_ (nelisp-ec-insert "alpha\nbeta\ngamma\n"))
          (w (emacs-window-selected-window)) (h (emacs-redisplay-init)))
     (emacs-window-set-window-buffer w b)
     (emacs-window-set-window-point w 1)
     (let* ((m (emacs-redisplay-redisplay-window h w))
            (rows (emacs-redisplay-glyph-matrix-rows m))
            (beta (emacs-redisplay-glyph-row-glyphs (aref rows 1)))
            (tokens (symbol-function 'emacs-redisplay--display-tokens)) (calls 0))
       (nelisp-ec-goto-char 1) (nelisp-ec-insert "X")
       (emacs-window-set-window-point w 2)
       (cl-letf (((symbol-function 'emacs-redisplay--display-tokens)
                  (lambda (&rest args) (setq calls (1+ calls)) (apply tokens args))))
         (emacs-redisplay-redisplay-window h w))
       (should (= calls 0))
       (should (equal "Xalpha" (emacs-redisplay-glyph-row-text (aref rows 0))))
       (should (eq beta (emacs-redisplay-glyph-row-glyphs (aref rows 1))))
       (should (= 8 (emacs-redisplay--effective-buf-pos (aref rows 1) (aref beta 0))))
       (should-not (aref (emacs-redisplay-glyph-matrix-dirty-set m) 1))
       (should (equal '(0 . 1) (emacs-redisplay-glyph-matrix-cursor m)))))))

(ert-deftest gui-incremental/large-viewport-does-not-read-full-buffer ()
  (gui-incremental--world
   (let* ((b (generate-new-buffer " *incremental-native*"))
          (w (emacs-window-selected-window)) (h (emacs-redisplay-init))
          (emacs-redisplay-truncate-lines nil))
     (unwind-protect
         (progn
           (with-current-buffer b
             (insert (make-string 100000 ?a))
             (setq truncate-lines nil word-wrap nil mode-line-format nil
                        font-lock-mode t jit-lock-mode t)
             (goto-char 2))
           (emacs-window-set-window-buffer w b)
           (emacs-window-set-window-point w 2)
           (cl-letf (((symbol-function 'emacs-redisplay--buffer-string)
                      (lambda (&rest _) (ert-fail "full-buffer read"))))
             (let ((m (emacs-redisplay-redisplay-window h w)))
               (should (equal '(0 . 1) (emacs-redisplay-glyph-matrix-cursor m)))
               (should (= (emacs-window-window-height w) (length (emacs-redisplay-glyph-matrix-rows m)))))))
       (kill-buffer b)))))

(ert-deftest gui-incremental/paint-restores-cursor-and-reuses-cell-rows ()
  (gui-incremental--world
   (let* ((b (nelisp-ec-generate-new-buffer "damage"))
          (nelisp-ec--current-buffer b) (_ (nelisp-ec-insert "alpha\nbeta\n"))
          (w (emacs-window-selected-window)) (h (emacs-redisplay-init))
          (r (vector 0 0 0 0 nil 80 25 (vector 0)
                     nil nil nil (make-vector 4 nil)))
          (nelisp-gui-pango-force-paint t) (mark-active nil) (draws nil))
     (emacs-window-set-window-buffer w b)
     (emacs-window-set-window-point w 1)
     (cl-letf (((symbol-function 'nelisp-gui-xcb-check) (lambda (&rest _) t))
               ((symbol-function 'nelisp-gui-xcb-call) (lambda (&rest _) 0))
               ((symbol-function 'nelisp-gui-pango--source) (lambda (&rest _) nil))
               ((symbol-function 'nelisp-gui-pango--rect) (lambda (&rest _) nil))
               ((symbol-function 'nelisp-gui-menu-paint) (lambda (&rest _) nil))
               ((symbol-function 'nelisp-gui-pango-row)
                (lambda (_r _row _left top _width) (push top draws))))
       (nelisp-gui-pango-paint r h)
       (should (= (length draws) (emacs-window-window-height w)))
       (nelisp-gui-pango--ensure-cells r)
       (let ((cells (aref (aref (cdr (assq (emacs-window-id w) (aref r 8))) 1) 1)))
         (should cells)
         (setq draws nil)
         (nelisp-gui-pango-paint r h)
         (should-not draws)
         (should (equal '(0 . 0) (emacs-redisplay-glyph-matrix-cursor
                                   (emacs-redisplay-glyph-matrix h w))))
         (should (eq cells (aref (aref (cdr (assq (emacs-window-id w) (aref r 8))) 1) 1))))
       (setq draws nil)
       (emacs-window-set-window-point w 7)
       (nelisp-gui-pango-paint r h)
       (should (equal (sort draws #'<) '(0 1)))
       (setq draws nil nelisp-gui-pango-force-paint t)
       (nelisp-gui-pango-paint r h)
       (should (= (length draws) (emacs-window-window-height w)))))))

(ert-deftest gui-incremental/face-spans-reuse-with-shift-and-invalidate-on-change ()
  (gui-incremental--world
   (let* ((b (generate-new-buffer " *incremental-faces*"))
          (w (emacs-window-selected-window)) (h (emacs-redisplay-init)))
     (unwind-protect
         (progn
           (with-current-buffer b
             (insert "alpha\nbeta\ngamma\n")
             (put-text-property 7 11 'face '(:underline t))
             (setq mode-line-format nil
                        font-lock-mode t jit-lock-mode t)
             (goto-char 1))
           (emacs-window-set-window-buffer w b)
           (emacs-window-set-window-point w 1)
           (let* ((m (emacs-redisplay-redisplay-window h w))
                  (rows (emacs-redisplay-glyph-matrix-rows m))
                  (beta (emacs-redisplay-glyph-row-glyphs (aref rows 1)))
                  (glyph (aref beta 0)))
             (should (cdr (assq :underline (emacs-redisplay-glyph-realized-face glyph))))
             (with-current-buffer b (insert "X"))
             (emacs-window-set-window-point w 2)
             (emacs-redisplay-redisplay-window h w)
             (should (eq beta (emacs-redisplay-glyph-row-glyphs (aref rows 1))))
             (should (eq glyph (aref (emacs-redisplay-glyph-row-glyphs (aref rows 1)) 0)))
             (should (= 8 (emacs-redisplay--effective-buf-pos (aref rows 1) (aref beta 0))))
             (with-current-buffer b (remove-text-properties 8 12 '(face nil)))
             (emacs-redisplay-redisplay-window h w)
             (should-not (eq glyph (aref (emacs-redisplay-glyph-row-glyphs (aref rows 1)) 0)))
             (should-not (cdr (assq :underline
                                   (emacs-redisplay-glyph-realized-face
                                    (aref (emacs-redisplay-glyph-row-glyphs (aref rows 1)) 0)))))))
       (kill-buffer b)))))

(ert-deftest gui-incremental/region-movement-invalidates-shared-glyphs ()
  (gui-incremental--world
   (let* ((b (generate-new-buffer " *incremental-region*"))
          (w (emacs-window-selected-window)) (h (emacs-redisplay-init)))
     (unwind-protect
         (progn
           (emacs-redisplay-defface 'region '(:underline t))
           (with-current-buffer b
             (insert "alpha\nbeta\n")
             (setq mode-line-format nil transient-mark-mode t)
             (set-mark 1) (goto-char 4) (setq mark-active t))
           (emacs-window-set-window-buffer w b)
           (emacs-window-set-window-point w 4)
           (let* ((m (emacs-redisplay-redisplay-window h w))
                  (row (aref (emacs-redisplay-glyph-matrix-rows m) 0)))
             (should (cdr (assq :underline (emacs-redisplay-glyph-realized-face
                                           (aref (emacs-redisplay-glyph-row-glyphs row) 2)))))
             (with-current-buffer b (goto-char 2) (setq mark-active t))
             (emacs-window-set-window-point w 2)
             (emacs-redisplay-redisplay-window h w)
             (should-not (cdr (assq :underline (emacs-redisplay-glyph-realized-face
                                               (aref (emacs-redisplay-glyph-row-glyphs row) 2)))))))
       (kill-buffer b)))))

(ert-deftest gui-incremental/cached-propertized-mode-line-keeps-base-face ()
  (gui-incremental--world
   (let* ((b (generate-new-buffer " *incremental-mode*"))
          (w (emacs-window-selected-window)) (h (emacs-redisplay-init))
          (emacs-redisplay-paint-mode-line-p t))
     (unwind-protect
         (progn
           (emacs-redisplay-defface 'mode-line '(:inverse-video t))
           (emacs-redisplay-defface 'header-line '(:underline t))
           (emacs-redisplay-defface 'bold '(:weight bold))
           (with-current-buffer b
             (setq mode-line-format '((:propertize "mode" face bold))
                   header-line-format '((:propertize "head" face bold))))
           (emacs-window-set-window-buffer w b)
           (let* ((m (emacs-redisplay-redisplay-window h w))
                  (rows (emacs-redisplay-glyph-matrix-rows m))
                  (mode (aref (emacs-redisplay-glyph-row-glyphs
                               (aref rows (1- (length rows)))) 0))
                  (header (aref (emacs-redisplay-glyph-row-glyphs (aref rows 0)) 0)))
             (should (eq (plist-get (emacs-redisplay-glyph-face mode) :weight) 'bold))
             (should (eq (plist-get (emacs-redisplay-glyph-face header) :weight) 'bold))
             (should (cdr (assq :reverse (emacs-redisplay-glyph-realized-face mode))))
             (should (cdr (assq :underline (emacs-redisplay-glyph-realized-face header))))))
       (kill-buffer b)))))

(ert-deftest gui-incremental/tty-mode-line-custom-format-has-no-unbound-cache ()
  (gui-incremental--world
   (let* ((b (nelisp-ec-generate-new-buffer "tty-mode"))
          (w (emacs-window-selected-window)))
     (emacs-window-set-window-buffer w b)
     (emacs-buffer-set-buffer-local-value 'mode-line-format b '(" " "%b" " custom"))
     (should (equal " tty-mode custom"
                    (mapconcat #'car (emacs-redisplay-mode-line-spans w 80 1) ""))))))

(ert-deftest gui-incremental/dynamic-mode-line-evaluates-on-input-changes ()
  (gui-incremental--world
   (let* ((b (generate-new-buffer " *incremental-eval*"))
          (w (emacs-window-selected-window)) (h (emacs-redisplay-init))
          (emacs-redisplay-paint-mode-line-p t) (calls 0))
     (unwind-protect
         (progn
           (with-current-buffer b
             (insert "first\n")
             (setq mode-line-format '((:eval (gui-incremental--eval-mode-line)))))
           (emacs-window-set-window-buffer w b)
           (cl-letf (((symbol-function 'gui-incremental--eval-mode-line)
                      (lambda () (setq calls (1+ calls))
                        (format "end=%d" emacs-redisplay--mode-line-end))))
             (emacs-redisplay-redisplay-window h w)
             (should (= calls 1))
             (with-current-buffer b (goto-char (point-max)) (insert "x"))
             (emacs-redisplay-redisplay-window h w)
             (should (= calls 2))
             ;; Unchanged inputs reuse the prior dynamic format; explicit
             ;; invalidation or another input change evaluates it again.
             (emacs-redisplay-redisplay-window h w)
             (should (= calls 2))
             (let* ((m (emacs-redisplay-glyph-matrix h w))
                    (row (aref (emacs-redisplay-glyph-matrix-rows m)
                               (1- (emacs-redisplay-glyph-matrix-height m)))))
               (should (string-prefix-p "end=8" (emacs-redisplay-glyph-row-text row))))))
       (kill-buffer b)))))

(ert-deftest gui-incremental/mode-line-literal-runs-preserve-faces-and-escapes ()
  (let* ((buffer (nelisp-ec-generate-new-buffer "literal-mode-line"))
         (text (concat (propertize "abc" 'face 'bold) "def%%!%"))
         (spans (emacs-redisplay--ml-string text buffer 'mode-line 80 nil)))
    (should (equal "abcdef%!%" (mapconcat #'car spans "")))
    (should (equal '(bold mode-line) (cdar spans)))
    (should (equal "abc" (caar spans)))
    (should (equal "def%%!%"
                   (mapconcat #'car (emacs-redisplay--ml-string
                                    "def%%!%" buffer 'mode-line 80 t) "")))))

(ert-deftest gui-incremental/lazy-hit-map-follows-an-edit-before-query ()
  (gui-incremental--world
   (let* ((b (nelisp-ec-generate-new-buffer "lazy-hits"))
          (nelisp-ec--current-buffer b) (_ (nelisp-ec-insert "alpha\nbeta\n"))
          (w (emacs-window-selected-window)) (h (emacs-redisplay-init))
          (r (vector 0 0 0 0 nil 80 25 (vector 0) nil nil nil (make-vector 4 nil)))
          (nelisp-gui-frontend--renderer r)
          (nelisp-gui-pango--cells nil) (nelisp-gui-pango--cells-dirty t)
          (nelisp-gui-pango-force-paint t) (mark-active nil))
     (emacs-window-set-window-buffer w b)
     (emacs-window-set-window-point w 1)
     (cl-letf (((symbol-function 'nelisp-gui-xcb-check) (lambda (&rest _) t))
               ((symbol-function 'nelisp-gui-xcb-call) (lambda (&rest _) 0))
               ((symbol-function 'nelisp-gui-pango--source) (lambda (&rest _) nil))
               ((symbol-function 'nelisp-gui-pango--rect) (lambda (&rest _) nil))
               ((symbol-function 'nelisp-gui-menu-paint) (lambda (&rest _) nil))
               ((symbol-function 'nelisp-gui-pango-row) (lambda (&rest _) nil)))
       (nelisp-gui-pango-paint r h)
       (should (= 7 (nth 1 (cl-find "b" (nelisp-gui-pango-provider :cells)
                                   :key (lambda (cell) (nth 8 cell)) :test #'equal))))
       (nelisp-ec-goto-char 1) (nelisp-ec-insert "X")
       (emacs-window-set-window-point w 2)
       (nelisp-gui-pango-paint r h)
       (should nelisp-gui-pango--cells-dirty)
       (should (= 8 (nth 1 (cl-find "b" (nelisp-gui-pango-provider :cells)
                                   :key (lambda (cell) (nth 8 cell)) :test #'equal))))
       (should-not nelisp-gui-pango--cells-dirty)))))

(ert-deftest gui-incremental/mode-line-parse-cache-keeps-dynamic-values-and-mutations ()
  (gui-incremental--world
   (let* ((b (nelisp-ec-generate-new-buffer "parse-cache"))
          (nelisp-ec--current-buffer b) (_ (nelisp-ec-insert "abc"))
          (emacs-redisplay--ml-plain-cache nil) (text (copy-sequence "%b %c%")))
     (should (equal "parse-cache 3%"
                    (mapconcat #'car (emacs-redisplay--ml-string text b 'mode-line 80 nil) "")))
     (nelisp-ec-goto-char 1)
     (should (equal "parse-cache 0%"
                    (mapconcat #'car (emacs-redisplay--ml-string text b 'mode-line 80 nil) "")))
     (aset text 1 ?l)
     (should (equal "1 0%"
                    (mapconcat #'car (emacs-redisplay--ml-string text b 'mode-line 80 nil) "")))
     (put-text-property 0 2 'face 'bold text)
     (should (equal '(bold mode-line)
                    (cdar (emacs-redisplay--ml-string text b 'mode-line 80 nil)))))))

(require 'nelisp-gui-frontend)

(ert-deftest g4-adapters/nested-insertion-retains-outer-event ()
  (let ((nelisp-gui-frontend--self-insert-event ?z) seen)
    (cl-letf (((symbol-function 'nelisp-gui-frontend--pure-buffer-p) (lambda () t))
              ((symbol-function 'nelisp-gui-frontend--point) (lambda () 1))
              ((symbol-function 'emacs-edit-self-insert-direct)
               (lambda (event)
                 (when (= event ?a) (nelisp-gui-frontend--run-self-insert ?b nil))
                 (push event seen))))
      (nelisp-gui-frontend--run-self-insert ?a nil)
      (should (equal seen '(97 98)))
      (should (= nelisp-gui-frontend--self-insert-event ?z)))))

(defun gui-incremental--reference-row-hash (row-vec)
  "Return a stable hash for ROW-VEC (vector of glyphs).
The hash mixes char + the *realized* face alist (Phase 3.B.1) so a
text-property face change that resolves to a different SGR triggers
diff redraw even if the raw spec stayed identical (= e.g. registry
mutation under the same face name)."
  (let ((h 0)
        (i 0)
        (len (length row-vec)))
    (while (< i len)
      (let* ((g (aref row-vec i))
             (c (if g (emacs-redisplay-glyph-char g) 0))
             (f (if g (or (emacs-redisplay-glyph-realized-face g)
                          (emacs-redisplay-glyph-face g))
                  nil)))
        ;; Mix char + sxhash of face into a 32-bit mask.
        (setq h (logand #xFFFFFFFF
                        (+ (* h 31)
                           (logxor c (sxhash-equal f))))))
      (setq i (1+ i)))
    h))


(ert-deftest gui-incremental/empty-padding-keeps-the-original-row-hash ()
  (let ((emacs-redisplay--nil-padding-cache nil))
    (dolist (width '(1 12 80 132))
      (dotimes (used (1+ width))
        (let ((vec (make-vector width nil)))
          (dotimes (i used)
            (aset vec i (emacs-redisplay--make-glyph
                         :char (+ 32 (% i 90)) :width 1
                         :face (and (= (% i 3) 0) 'mode-line)
                         :realized-face (and (= (% i 5) 0) '((:bold . t))))))
          (should (= (gui-incremental--reference-row-hash vec)
                     (emacs-redisplay--row-hash vec used))))))))

(ert-deftest gui-incremental/service-retains-real-timers-and-skips-empty-lists ()
  (let ((timer-list nil) (timer-idle-list nil)
        (nelisp-gui-frontend--paint-needed nil) calls)
    (cl-letf (((symbol-function 'emacs-process-dispatch-pending) (lambda () nil))
              ((symbol-function 'emacs-timer-run-pending)
               (lambda () (push 'regular calls) 1))
              ((symbol-function 'emacs-timer-idle-seconds) (lambda () 0))
              ((symbol-function 'emacs-timer-run-idle)
               (lambda (_) (push 'idle calls) 1)))
      (nelisp-gui-frontend--service)
      (should-not calls)
      (setq timer-list '(timer) timer-idle-list '(idle-timer))
      (nelisp-gui-frontend--service)
      (should (equal calls '(idle regular)))
      (should nelisp-gui-frontend--paint-needed))))

(ert-deftest gui-incremental/pango-scratch-owners-reuse-grow-and-close ()
  (let ((r (vector 0 0 0 0 nil 80 25 nil nil nil nil (make-vector 4 nil) nil nil))
        (next 100) allocated released text-addresses
        (bytes (make-hash-table :test 'equal)))
    (cl-letf (((symbol-function 'nl-ffi-memory-allocate)
               (lambda (size)
                 (setq next (+ next 100)) (push next allocated)
                 (vector 'nl-ffi-memory-owner next size size)))
              ((symbol-function 'nl-ffi-memory-address) (lambda (owner) (aref owner 1)))
              ((symbol-function 'nl-ffi-memory-release)
               (lambda (owner) (push (aref owner 1) released)))
              ((symbol-function 'ptr-write-bytes)
               (lambda (p raw)
                 (dotimes (i (length raw))
                   (puthash (cons p i) (aref raw i) bytes))
                 (length raw)))
              ((symbol-function 'ptr-write-u8)
               (lambda (p offset value) (puthash (cons p offset) value bytes)))
              ((symbol-function 'nl-ffi-libffi-u32)
               (lambda (_p offset) (if (= offset 0) 7 11)))
              ((symbol-function 'nelisp-gui-xcb-call)
               (lambda (name _signature &rest args)
                 (when (equal name "pango_layout_set_text")
                   (push (nth 1 args) text-addresses)) 0)))
      (nelisp-gui-pango--text 42 "a" r)
      (nelisp-gui-pango--text 42 "日本" r)
      (should (equal text-addresses '(200 200)))
      (should (= 0 (gethash '(200 . 6) bytes)))
      (nelisp-gui-pango--text 42 (make-string 300 ?x) r)
      (should (equal released '(200)))
      (should (= 300 (car text-addresses)))
      (should (= 0 (gethash '(300 . 300) bytes)))
      (should (equal (nelisp-gui-pango--size 42 r) '(7 . 11)))
      (should (equal (nelisp-gui-pango--size 42 r) '(7 . 11)))
      (should (= 3 (length allocated)))
      (nelisp-gui-pango-close r)
      (should (equal (sort released #'<) '(200 300 400)))
      (should-not (aref r 12)) (should-not (aref r 13)))))

(ert-deftest gui-incremental/pango-fontset-runs-use-utf8-byte-ranges ()
  (cl-letf (((symbol-function 'emacs-cc-fontset-1--frame-rules)
             (lambda (&optional _) '(((#x3000 . #x9fff) . "IPAMincho")))))
    (should (equal (nelisp-gui-pango--font-family-runs "A日あ漢x")
                   (list (vector "IPAMincho" 1 10)))))
  (cl-letf (((symbol-function 'emacs-cc-fontset-1--frame-rules)
             (lambda (&optional _) '((?日 . "IPAMincho")))))
    (should (equal (nelisp-gui-pango--font-family-runs "日A日")
                   (list (vector "IPAMincho" 0 3)
                         (vector "IPAMincho" 4 7))))))

(ert-deftest gui-incremental/pango-fontset-attributes-own-their-ranges ()
  (let ((calls nil) (writes nil) (owner-released nil))
    (cl-letf (((symbol-function 'nl-ffi-memory-cstring)
               (lambda (family) (list 'owner family)))
              ((symbol-function 'nl-ffi-memory-address)
               (lambda (owner) (if (eq (car owner) 'owner) 50 0)))
              ((symbol-function 'nl-ffi-memory-release)
               (lambda (owner) (setq owner-released (eq (car owner) 'owner))))
              ((symbol-function 'ptr-write-u32)
               (lambda (pointer offset value)
                 (push (list pointer offset value) writes)))
              ((symbol-function 'nelisp-gui-xcb-call)
               (lambda (name _signature &rest args)
                 (push (cons name args) calls)
                 (cond ((equal name "pango_attr_list_new") 100)
                       ((equal name "pango_attr_family_new") 200)
                       (t 0)))))
      (nelisp-gui-pango--set-font-family-runs 300
                                              (list (vector "IPAMincho" 1 4)))
      (should owner-released)
      (should (equal (nreverse writes)
                     (let ((offset (if (> most-positive-fixnum 4294967295) 8 4)))
                       (list (list 200 offset 1)
                             (list 200 (+ offset 4) 4)))))
      (should (assoc "pango_layout_set_attributes" calls))
      (should (assoc "pango_attr_list_unref" calls)))))

(ert-deftest gui-incremental/os-wait-honors-outgoing-selection-deadline ()
  (let ((nelisp-gui-selection--sends nil))
    (cl-letf (((symbol-function 'emacs-process-wait-source-p) (lambda () nil))
              ((symbol-function 'emacs-timer-next-delay) (lambda (maximum) maximum)))
      (should (= (nelisp-gui-frontend--wait-ms) 1000.0))
      (let ((now (float-time)))
        (setq nelisp-gui-selection--sends
              (list (vector nil nil nil nil nil nil (+ now 2.0) (+ now 15.0))
                    (vector nil nil nil nil nil nil (+ now 0.5) (+ now 15.0)))))
      (let ((delay (nelisp-gui-frontend--wait-ms)))
        (should (<= delay 500.0))
        (should (> delay 400.0)))
      (should (= (nelisp-gui-selection-next-delay 0.05) 0.05))
      (aset (car nelisp-gui-selection--sends) 6 (- (float-time) 1.0))
      (should (= (nelisp-gui-frontend--wait-ms) 0.0)))))

(ert-deftest g4-scalar-cache/unsupported-signatures-remain-with-provider ()
  (dolist (signature '([:uint32 :pointer :pointer :pointer :pointer :pointer :pointer :pointer]
                       [:uint32 :pointer :pointer :pointer :pointer :double]
                       [:double :pointer] [:float :pointer] [:uint32 :float]
                       [(:struct :uint32) :pointer] [:uint32 :void]))
    (let ((nelisp-gui-xcb--calls (make-hash-table :test 'eq))
          (provider 0) (prepared 0) (direct 0)
          (args (make-list (1- (length signature)) 1)))
      (cl-letf (((symbol-function 'nl-ffi-libffi-scalar)
                 (lambda (&rest _) (setq provider (1+ provider)) 7))
                ((symbol-function 'nl-ffi-libffi-prepare)
                 (lambda (&rest _) (setq prepared (1+ prepared)) [0 42]))
                ((symbol-function 'ptr-call)
                 (lambda (&rest _) (setq direct (1+ direct)) 7))
                ((symbol-function 'ptr-call-typed)
                 (lambda (&rest _) (setq direct (1+ direct)) 7)))
        (should (= 7 (apply #'nelisp-gui-xcb-call "cache_test" signature args)))
        (should (= 7 (apply #'nelisp-gui-xcb-call "cache_test" signature args)))
        (should (= provider 2))
        (should (= prepared 0))
        (should (= direct 0))
        (should (= (hash-table-count nelisp-gui-xcb--calls) 0))))))

(ert-deftest g4-scalar-cache/supported-signature-caches-and-validates ()
  (let ((nelisp-gui-xcb--calls (make-hash-table :test 'eq))
        (provider 0) (prepared 0) (direct 0))
    (cl-letf (((symbol-function 'nl-ffi-libffi-scalar)
               (lambda (&rest _) (setq provider (1+ provider)) 7))
              ((symbol-function 'nl-ffi-libffi-prepare)
               (lambda (&rest _) (setq prepared (1+ prepared)) [0 42]))
              ((symbol-function 'ptr-call-typed)
               (lambda (address mask &rest args)
                 (should (= address 42)) (should (= mask 2))
                 (should (equal args '(1 2.0 3 4 5 6)))
                 (setq direct (1+ direct)) 7)))
      (dotimes (_ 2)
        (should (= 7 (nelisp-gui-xcb-call "cache_test"
                                        [:uint32 :pointer :double :uint8 :sint32 :uint64 :pointer]
                                        1 2 3 4 5 6))))
      (should (= provider 1)) (should (= prepared 1)) (should (= direct 1))
      (should-error (nelisp-gui-xcb-call "cache_test"
                                       [:uint32 :pointer :double :uint8 :sint32 :uint64 :pointer]
                                       1 2 3) :type 'nl-ffi-wrong-arity)
      (should-error (nelisp-gui-xcb-call "cache_test"
                                       [:uint32 :pointer :double :uint8 :sint32 :uint64 :pointer]
                                       "bad" 2 3 4 5 6) :type 'wrong-type-argument))))

(ert-deftest g4-scalar-cache/mutated-signature-rechecks-provider ()
  (let ((nelisp-gui-xcb--calls (make-hash-table :test 'eq))
        (signature (vector :uint32 :pointer)) (provider 0) (direct 0))
    (cl-letf (((symbol-function 'nl-ffi-libffi-scalar)
               (lambda (&rest _) (setq provider (1+ provider)) 7))
              ((symbol-function 'nl-ffi-libffi-prepare) (lambda (&rest _) [0 42]))
              ((symbol-function 'ptr-call) (lambda (&rest _) (setq direct (1+ direct)) 7)))
      (should (= 7 (nelisp-gui-xcb-call "cache_test" signature 1)))
      (aset signature 0 :double)
      (should (= 7 (nelisp-gui-xcb-call "cache_test" signature 1)))
      (should (= provider 2)) (should (= direct 0)))))

(ert-deftest gui-incremental/ltr-paragraph-direction-skips-gnu-scan ()
  (with-temp-buffer
    (insert "ASCII 日本語の文章\n次の行も左から右")
    (let ((emacs-redisplay--visible-rtl-strong-p nil))
      (cl-letf (((symbol-function 'current-bidi-paragraph-direction)
                 (lambda (&rest _) (ert-fail "LTR redisplay scanned bidi paragraphs"))))
        (should (eq 'left-to-right
                    (emacs-redisplay--pixel-buffer-paragraph-direction
                     (current-buffer) (point-min) (buffer-string))))))))

(ert-deftest gui-incremental/rtl-direction-caches-by-paragraph-and-tick ()
  (with-temp-buffer
    (insert "paragraph line one\nparagraph line two\n\nnext paragraph")
    (let ((emacs-redisplay--visible-rtl-strong-p t)
          (calls 0))
      (cl-letf (((symbol-function 'current-bidi-paragraph-direction)
                 (lambda (&rest _) (setq calls (1+ calls)) 'right-to-left)))
        (should (eq 'right-to-left
                    (emacs-redisplay--pixel-buffer-paragraph-direction
                     (current-buffer) 2 "paragraph line one")))
        (should (eq 'right-to-left
                    (emacs-redisplay--pixel-buffer-paragraph-direction
                     (current-buffer) 24 "paragraph line two")))
        (should (= calls 1))
        (goto-char (point-max))
        (insert "x")
        (emacs-redisplay--pixel-buffer-paragraph-direction
         (current-buffer) 2 "paragraph line one")
        (should (= calls 2))))))

(ert-deftest gui-incremental/unchanged-rendered-mode-line-reuses-spans ()
  (with-temp-buffer
    (insert "stable")
    (set-buffer-modified-p nil)
    (setq-local mode-line-format (default-value 'mode-line-format))
    (setq-local header-line-format nil)
    (let ((noninteractive nil)
          (format-calls 0)
          first second)
      (cl-letf (((symbol-function 'format-mode-line)
                 (lambda (&rest _)
                   (setq format-calls (1+ format-calls))
                   "stable")))
        (setq first (emacs-redisplay--snapshot-line-spans
                     nil (current-buffer) 80))
        (let ((calls-after-first format-calls))
          (setq second (emacs-redisplay--snapshot-line-spans
                        nil (current-buffer) 80 first))
          (should (= format-calls calls-after-first)))
        (should (eq (car first) (car second)))
        (should (eq (cadr first) (cadr second)))
        (set-buffer-modified-p t)
        (let ((third (emacs-redisplay--snapshot-line-spans
                      nil (current-buffer) 80 second)))
          (should-not (eq (car second) (car third))))))))


(ert-deftest gui-incremental/dynamic-mode-line-eval-uses-span-walker-once ()
  (with-temp-buffer
    (insert "xy")
    (setq-local mode-line-format '("R26 " (:eval (number-to-string (point)))))
    (setq-local header-line-format nil)
    (goto-char (point-min))
    (let ((noninteractive nil)
          (eval-calls 0)
          first second)
      (cl-letf (((symbol-function 'format-mode-line)
                 (lambda (&rest _)
                   (ert-fail "Dynamic mode-line called format-mode-line")))
                ((symbol-function 'emacs-redisplay--ml-eval-form)
                 (lambda (form buffer)
                   (setq eval-calls (1+ eval-calls))
                   (with-current-buffer buffer
                     (eval form t)))))
        (setq first (emacs-redisplay--snapshot-line-spans
                     nil (current-buffer) 80))
        (goto-char (point-max))
        (setq second (emacs-redisplay--snapshot-line-spans
                      nil (current-buffer) 80 first)))
      (should (= eval-calls 2))
      (should (equal "R26 1" (nth 2 first)))
      (should (equal "R26 3" (nth 2 second))))))

(ert-deftest gui-incremental/eob-append-reuses-complete-source-rows ()
  (gui-incremental--world
   (let* ((buffer (generate-new-buffer " *r26-source-append*"))
          (window (emacs-window-selected-window))
          (emacs-redisplay--pixel-cell-width nil)
          (emacs-redisplay--pixel-truncation-glyph nil)
          (emacs-redisplay--pixel-row-capacity nil)
          (emacs-redisplay--pixel-truncation-width nil)
          (calls 0)
          (original (symbol-function 'emacs-redisplay--source-value)))
     (unwind-protect
         (progn
           (with-current-buffer buffer (insert "first line\nsecond line\n"))
           (emacs-window-set-window-buffer window buffer)
           (let ((text (with-current-buffer buffer (buffer-string)))
                 rows)
             (cl-letf (((symbol-function 'emacs-redisplay--source-value)
                        (lambda (&rest args)
                          (setq calls (1+ calls))
                          (apply original args))))
               (setq rows
                     (emacs-redisplay--source-entries
                      window text 1 (with-current-buffer buffer (point-max))
                      80 buffer nil))
               (should (= 3 (length rows)))
               (setq calls 0)
               (with-current-buffer buffer
                 (goto-char (point-max))
                 (insert "x"))
               (setq text (with-current-buffer buffer (buffer-string)))
               (setq rows
                     (emacs-redisplay--source-entries
                      window text 1 (with-current-buffer buffer (point-max))
                      80 buffer nil))
               (should (= 1 calls))
               (should (= 3 (length rows)))))
           (emacs-window-set-window-parameter
            window 'emacs-redisplay-source-cache nil))
       (kill-buffer buffer)))))


(ert-deftest gui-incremental/frontend-paint-uses-cached-environment-flags ()
  (let ((nelisp-gui-frontend--fixture-mode nil)
        (nelisp-gui-frontend--state-log nil)
        (nelisp-gui-frontend--timing nil)
        (nelisp-gui-frontend--latency-check nil)
        (nelisp-gui-frontend--profile nil)
        (nelisp-gui-frontend--xcb [nil 17])
        (nelisp-gui-frontend--logged-echo nil)
        (nelisp-gui-menu--popup nil)
        (window 'r26-test-window)
        (buffer (generate-new-buffer " *r26-paint*")))
    (unwind-protect
        (cl-letf (((symbol-function 'getenv)
                   (lambda (&rest _)
                     (ert-fail "GUI paint read the process environment")))
                  ((symbol-function 'nelisp-gui-frontend--update-title) #'ignore)
                  ((symbol-function 'emacs-window-selected-window)
                   (lambda () window))
                  ((symbol-function 'emacs-window-window-buffer)
                   (lambda (&rest _) buffer))
                  ((symbol-function 'nelisp-ec-current-buffer) (lambda () nil))
                  ((symbol-function 'nelisp-gui-pango-paint) (lambda (&rest _) nil))
                  ((symbol-function 'emacs-redisplay-glyph-matrix)
                   (lambda (&rest _) nil))
                  ((symbol-function 'nelisp-gui-pango--redisplay-window-matrix)
                   (lambda (&rest _) nil))
                  ((symbol-function 'nelisp-gui-frontend--point) (lambda () 1))
                  ((symbol-function 'emacs-window-window-start)
                   (lambda (&rest _) 1)))
          (nelisp-gui-frontend--paint))
      (kill-buffer buffer))))


(ert-deftest gui-incremental/toolbar-items-cache-tracks-update-inputs ()
  (let ((selected-window (list 'selected-window))
        (selected-buffer nil)
        (active-maps (list (list 'map-a) (list 'map-b)))
        (tool-bar-map (list 'source-map))
        (tool-bar-mode t)
        (tool-bar-always-show-default nil)
        (tool-bar-max-label-size 14)
        (emacs-keymap-mutation-epoch 10)
        (nelisp-gui-toolbar--items-cache-context nil)
        (nelisp-gui-toolbar--items-cache nil)
        (calls 0)
        other-buffer)
    (with-temp-buffer
      (setq selected-buffer (current-buffer))
      (let ((window selected-window)
            (first nil)
            (second nil))
        (cl-letf (((symbol-function 'emacs-window-selected-window)
                   (lambda () window))
                  ((symbol-function 'emacs-window-window-buffer)
                   (lambda (_window) selected-buffer))
                  ((symbol-function 'current-active-maps)
                   (lambda (&rest _) active-maps))
                  ((symbol-function 'nelisp-gui-toolbar--items-uncached)
                   (lambda () (setq calls (1+ calls))
                     (list (list :event 'item :label (format "%d" calls))))))
          (set-buffer-modified-p nil)
          (setq first (nelisp-gui-toolbar--items))
          ;; current-active-maps can return a new list each call; the map
          ;; objects themselves are unchanged, so this remains a cache hit.
          (setq active-maps (copy-sequence active-maps))
          (goto-char (point-max))
          (setq second (nelisp-gui-toolbar--items))
          (should (equal first second))
          (should (= calls 1))
          ;; The clean-to-modified transition updates Save, but later edits
          ;; in the already modified buffer do not rebuild the item list.
          (set-buffer-modified-p t)
          (setq second (nelisp-gui-toolbar--items))
          (should (= calls 2))
          (insert "x")
          (should (equal second (nelisp-gui-toolbar--items)))
          (should (= calls 2))
          ;; Saving flips the state back; Save must be recomputed again.
          (set-buffer-modified-p nil)
          (nelisp-gui-toolbar--items)
          (should (= calls 3))
          (set-buffer-modified-p t)
          (nelisp-gui-toolbar--items)
          (should (= calls 4))
          ;; A different active map and a keymap mutation each invalidate.
          (setq active-maps (list (list 'map-c)))
          (nelisp-gui-toolbar--items)
          (should (= calls 5))
          (setq emacs-keymap-mutation-epoch 11)
          (nelisp-gui-toolbar--items)
          (should (= calls 6))
          ;; Selected window/buffer identity are part of the key as well.
          (setq window (list 'other-window))
          (nelisp-gui-toolbar--items)
          (should (= calls 7))
          (setq other-buffer (generate-new-buffer " *toolbar-cache-other*"))
          (setq selected-buffer other-buffer)
          (nelisp-gui-toolbar--items)
          (should (= calls 8))
          (setq tool-bar-map (list 'other-source-map))
          (nelisp-gui-toolbar--items)
          (should (= calls 9)))))
    (when (buffer-live-p other-buffer) (kill-buffer other-buffer))))

(ert-deftest gui-incremental/toolbar-cached-items-reevaluate-enable ()
  "A cache hit must still re-evaluate :enable and :visible (GNU
parse_tool_bar_item), so Cut/Copy follow the region without a rebuild."
  (let ((nelisp-gui-toolbar--items-cache-context nil)
        (nelisp-gui-toolbar--items-cache nil)
        (calls 0)
        (region nil)
        (shown t))
    (cl-letf (((symbol-function 'nelisp-gui-toolbar--items-context)
               (lambda () (vector 'same)))
              ((symbol-function 'nelisp-gui-toolbar--items-context-equal-p)
               (lambda (a b) (and a b (equal a b))))
              ((symbol-function 'nelisp-gui-toolbar--items-uncached)
               (lambda ()
                 (setq calls (1+ calls))
                 (list (list :event 'cut :label "Cut"
                             :enable-p t
                             :enable-form (list 'funcall (lambda () region)))
                       (list :event 'sep :separator t)
                       (list :event 'paste :label "Paste")
                       (list :event 'extra :label "Extra"
                             :visible-p t
                             :visible-form (list 'funcall (lambda () shown)))))))
      (let ((items (nelisp-gui-toolbar--items)))
        (should (= calls 1))
        (should-not (plist-get (car items) :enabled))
        (should (plist-get (nth 2 items) :enabled))
        (should (= (length items) 4)))
      (setq region t shown nil)
      (let ((items (nelisp-gui-toolbar--items)))
        (should (= calls 1))
        (should (plist-get (car items) :enabled))
        (should (= (length items) 3))))))

(ert-deftest gui-incremental/keymap-mutation-epoch-advances-for-writers ()
  (let ((emacs-keymap-mutation-epoch 0)
        (map (emacs-keymap-make-sparse-keymap)))
    (emacs-keymap-define-key map "a" 'command-a)
    (should (= emacs-keymap-mutation-epoch 1))
    (emacs-keymap-define-key-after map "b" 'command-b 'a)
    (should (= emacs-keymap-mutation-epoch 2))
    (emacs-keymap-set-keymap-parent map (emacs-keymap-make-sparse-keymap))
    (should (= emacs-keymap-mutation-epoch 3))
    ;; The public define-key bridge stores through
    ;; emacs-keymap-builtins--store-binding, which must advance it too.
    (require 'emacs-keymap-builtins)
    (emacs-keymap-builtins--define-key map [tool-probe] 'command-c)
    (should (> emacs-keymap-mutation-epoch 3))))

(ert-deftest gui-incremental/toolbar-image-lookup-avoids-redisplay-getenv ()
  (let ((nelisp-gui-toolbar--active-home "/fixture/nelisp-home")
        (reads 0)
        (image (list 'quote (list 'image :type 'xpm :file "missing.xpm"))))
    (cl-letf (((symbol-function 'getenv)
               (lambda (&rest _) (setq reads (1+ reads)) nil))
              ((symbol-function 'locate-file) (lambda (&rest _) nil))
              ((symbol-function 'file-exists-p) (lambda (&rest _) nil)))
      (nelisp-gui-toolbar--image-file image)
      (nelisp-gui-toolbar--image-file image)
      (should (= 0 reads)))))

(ert-deftest gui-incremental/recenter-reuses-row-content-by-input-key ()
  (let* ((glyph (emacs-redisplay--make-glyph :char ?x :buf-pos 10))
         (old-row (emacs-redisplay--make-glyph-row
                   :glyphs (vector glyph) :used 1 :hash 91
                   :start-pos 10 :end-pos 11))
         (key '(:source public-line-key 0))
         (states (emacs-redisplay--glyph-row-state-index
                  (vector old-row) (vector key)))
         (new-row (emacs-redisplay--make-glyph-row)))
    (emacs-redisplay--restore-glyph-row-state (gethash key states) new-row)
    (emacs-redisplay--shift-row-positions new-row 4 14 15)
    (should (eq glyph (aref (emacs-redisplay-glyph-row-glyphs new-row) 0)))
    (should (= 14 (emacs-redisplay-glyph-row-start-pos new-row)))
    (should (= 14 (emacs-redisplay--effective-buf-pos new-row glyph)))
    (should (= 15 (emacs-redisplay-glyph-row-end-pos new-row)))))

(ert-deftest gui-incremental/visible-eob-insert-keeps-window-start ()
  (gui-incremental--world
   (let* ((buffer (generate-new-buffer " *visible-eob-insert*"))
          (window (emacs-window-selected-window))
          (handle (emacs-redisplay-init))
          (emacs-redisplay-paint-mode-line-p t))
     (unwind-protect
         (progn
           (with-current-buffer buffer
             (dotimes (_ 50) (insert "visible source row\n"))
             (setq-local mode-line-format '(:eval (number-to-string (point))))
             (goto-char (point-max)))
           (emacs-window-set-window-buffer window buffer)
           (emacs-window-set-window-start window
                                          (with-current-buffer buffer
                                            (save-excursion
                                              (goto-char (point-max))
                                              (forward-line -20)
                                              (point))))
           (emacs-window-set-window-point window
                                          (with-current-buffer buffer (point-max)))
           (emacs-redisplay-redisplay-window handle window)
           (let ((start (emacs-window-start window)))
             (with-current-buffer buffer (goto-char (point-max)) (insert "x"))
             (emacs-window-set-window-point window
                                            (with-current-buffer buffer (point-max)))
             (emacs-redisplay-redisplay-window handle window)
             (should (= start (emacs-window-start window)))))
       (kill-buffer buffer)))))

(ert-deftest gui-incremental/default-line-height-uses-remapped-row-height ()
  (with-temp-buffer
    (setq-local face-remapping-alist '((default (:height 1.5))))
    (let ((metrics 0)
          (line-spacing 0))
      (cl-letf (((symbol-function 'emacs-frame-frame-char-height)
                 (lambda (&optional _frame) 18))
                ((symbol-function 'emacs-redisplay--pixel-face-metrics)
                 (lambda (face _buffer)
                   (setq metrics (1+ metrics))
                   (should (eq face 'default))
                   (list nil 22.5 27))))
        (should (= 27 (emacs-frame-pixels-default-line-height)))
        (should (= 1 metrics))))))

(defvar gui-incremental--format-eval-counter 0)

(ert-deftest gui-incremental/format-mode-line-evaluates-every-call ()
  "Public mode-line formatting evaluates every :eval form on each call."
  (let* ((buffer (generate-new-buffer " *gui-mode-line-freshness*"))
         (window (selected-window))
         (gui-incremental--format-eval-counter 0)
         (format '((:eval
                   (number-to-string
                    (cl-incf gui-incremental--format-eval-counter)))))
         (noninteractive nil))
    (unwind-protect
        (cl-letf (((symbol-function 'emacs-window-selected-window)
                   (lambda () window))
                  ((symbol-function 'emacs-window-window-buffer)
                   (lambda (&optional _window) buffer))
                  ((symbol-function 'emacs-window-window-frame)
                   (lambda (&optional _window) nil))
                  ((symbol-function 'emacs-window-window-parameter)
                   (lambda (&rest _args) nil))
                  ((symbol-function 'format-mode-line)
                   (lambda (format &optional face win buf)
                     (emacs-redisplay-format-mode-line
                      format face (or win window) (or buf buffer)))))
          (let ((first (format-mode-line format nil window buffer))
                second)
            (setq second (format-mode-line format nil window buffer))
            (should (equal first "1"))
            (should (equal second "2"))
            (should-not (equal first second))))
      (when (buffer-live-p buffer) (kill-buffer buffer)))))

(ert-deftest gui-incremental/trace-includes-numeric-paint-breakdown ()
  (let* ((path (make-temp-name
                (expand-file-name "redisplay-trace-" temporary-file-directory)))
         (record (list 'short nil nil 0 0 0.0 0.0 0.0 0.0 nil
                       0 0 0 0 nil 0 0 0 1.5 2.5 -1 3 nil nil
                       (list (list 0 1 1 '(1 23) 2.0 9))
                       23.0 24.0 25.0 26.0 27.0 28.0 29.0 30.0 24 1 2
                       0.0 0.0 0.0 0.0 0.0 0
                       [31.0 32.0 33.0]))
         (fields [1.0 2.0 3.0 4.0 5.0 6.0 7.0 8.0 9.0 10.0 11.0
                  12 13 800 600 15.0 16.0 17.0 18.0 19.0 20.0 21.0 22.0
                  23.0 24.0]))
    (unwind-protect
        (progn
          (emacs-redisplay--trace-write path record 20.0 0 fields)
          (with-temp-buffer
            (insert-file-contents path)
            (should
             (search-forward
              "scene_ms=1.000 mode_eval_ms=1.500 mode_paint_ms=2.000 header_eval_ms=2.500 header_paint_ms=3.000 toolbar_ms=4.000 menu_bar_ms=5.000 fringes_ms=6.000 scrollbar_ms=7.000 echo_ms=8.000 text_rows_ms=9.000 cursor_ms=10.000 flush_ms=11.000 upload_bytes=12 upload_rects=13 frame_width=800 frame_height=600 shape_row=-1 shape_code=3"
              nil t))
            (should
             (search-forward
              "mode_constructs=0:1:1:1.23:2.000 ml_fn=1.23/9 clear_ms=15.000 window_setup_ms=16.000 matrix_save_ms=17.000 damage_consume_ms=18.000 menu_ms=19.000 tooltip_ms=20.000 paint_other_ms=21.000 matrix_ms=22.000 fingerprint_ms=23.000 short_check_ms=24.000 cursor_check_ms=25.000 cursor_lines_ms=26.000 cursor_lookup_ms=27.000 cursor_hidden_ms=28.000 cursor_inputs_ms=29.000 cursor_spans_ms=30.000 cursor_guard_ms=0.000 cursor_refresh_ms=0.000 cursor_update_ms=0.000 cursor_other_ms=0.000 gc_ms=0.000 gc_count=0 hi_site=24 hi_btick=1 hi_ctick=2"
              nil t))
            (should
             (search-forward
              "font_lookup_ms=31.000 face_realize_ms=32.000 overlay_string_ms=33.000 fallback_ms=23.000 shaping_ms=24.000"
              nil t))
            (should
             (re-search-forward
              "face_generation=[0-9]+ font_cache_entries=[0-9]+ font_cache_resets=[0-9]+"
              nil t))))
      (when (file-exists-p path) (delete-file path)))))


(ert-deftest gui-incremental/pango-display-space-row-always-advances ()
  "Pango consumes cell-integral display glyphs instead of revisiting them."
  (let* ((nelisp-gui-pango-cell-width 9)
         (a (emacs-redisplay--make-glyph :char ?a))
         (b (emacs-redisplay--make-glyph :char ?b))
         (space (emacs-redisplay--make-glyph
                 :char ?\s :width 8 :display-spec '(space :align-to 10)
                 :pixel-advance 72))
         (c (emacs-redisplay--make-glyph :char ?c))
         (d (emacs-redisplay--make-glyph :char ?d))
         (glyphs (vector a b space nil nil nil nil nil nil nil c d))
         (row (emacs-redisplay--make-glyph-row :glyphs glyphs :used 12))
         runs)
    (with-timeout (1 (ert-fail "Pango row did not consume an aligned display space"))
      (cl-letf (((symbol-function 'nelisp-gui-pango--pixel-truncation-marker-p)
                 (lambda (_glyph) nil))
                ((symbol-function 'nelisp-gui-pango-run)
                 (lambda (_renderer text _face left _top cells pixel-offset advance _family _size)
                   (push (list text left cells pixel-offset advance) runs))))
        (nelisp-gui-pango-row nil row 0 0 12)))
    (setq runs (nreverse runs))
    (should (equal '("ab" " " "cd") (mapcar #'car runs)))
    (should (equal '(0 8 18 72) (nthcdr 1 (nth 1 runs))))))

(defvar gui-incremental--mode-line-frame-eval-count 0)

(ert-deftest gui-incremental/cursor-up-redisplay-evaluates-mode-line-once-per-frame ()
  "A cursor-up matrix update and its paint reuse one :eval result."
  (gui-incremental--world
   (let* ((buffer (generate-new-buffer " *mode-line-frame-eval*"))
          (window (emacs-window-selected-window))
          (handle (emacs-redisplay-init))
          (gui-incremental--mode-line-frame-eval-count 0)
          (emacs-redisplay-paint-mode-line-p t)
          branches)
     (unwind-protect
         (progn
           (with-current-buffer buffer
             (insert "first\nsecond\nthird\nfourth\n")
             (setq-local mode-line-format
                         '(:eval
                           (number-to-string
                            (cl-incf gui-incremental--mode-line-frame-eval-count))))
             (goto-char (point-max)))
           (emacs-window-set-window-buffer window buffer)
           (emacs-window-set-window-start window 1)
           (emacs-window-set-window-point
            window (with-current-buffer buffer (point-max)))
           (cl-letf (((symbol-function 'emacs-redisplay--window-xcb-p)
                      (lambda (_window) t)))
             ;; Establish the previous painted matrix, then count only the
             ;; cursor-up redisplay and the matching paint redisplay.
             (emacs-redisplay-redisplay-window handle window)
             (setq gui-incremental--mode-line-frame-eval-count 0)
             (with-current-buffer buffer
               (goto-char (point-max))
               (forward-line -1))
             (emacs-window-set-window-point
              window (with-current-buffer buffer (point)))
             (let ((emacs-redisplay-window-branch-hook
                    (list (lambda (_window branch) (push branch branches)))))
               (emacs-redisplay-redisplay-window handle window)
               (should (= 1 gui-incremental--mode-line-frame-eval-count))
               (should (memq 'cursor branches))
               ;; Paint can refresh the window end between its cursor check
               ;; and matrix request. It still belongs to this same frame.
               (let ((end (emacs-window-window-parameter
                           window 'emacs-redisplay-window-end)))
                 (emacs-window-set-window-parameter
                  window 'emacs-redisplay-window-end (1+ (or end 1))))
               (emacs-redisplay-redisplay-window handle window)
               (should (= 1 gui-incremental--mode-line-frame-eval-count)))))
       (when (buffer-live-p buffer) (kill-buffer buffer))))))

(ert-deftest gui-incremental/font-lock-spanning-edit-matches-full-rebuild ()
  "Edits that extend a string's font-lock syntax keep following rows equal."
  (gui-incremental--world
   (let* ((buffer (generate-new-buffer " *r43-font-lock-splice*"))
          (window (emacs-window-selected-window))
          (handle (emacs-redisplay-init))
          (branches nil)
          (emacs-redisplay-paint-mode-line-p nil)
          (emacs-redisplay-window-branch-hook
           (lambda (_window branch) (push branch branches))))
     (unwind-protect
         (progn
           (setf (emacs-window-total-cols window) 40
                 (emacs-window-total-lines window) 8)
           (with-current-buffer buffer
             (insert "(defun r43-sample ()\n  \"opening\n  middle\n  closing\"\n  (message \"tail\")\n")
             (dotimes (index 15)
               (insert (format "  (message \"row-%02d\")\n" index)))
             (emacs-lisp-mode)
             (font-lock-mode 1)
             (jit-lock-mode -1)
             (setq-local mode-line-format nil header-line-format nil)
             (goto-char (point-min)))
           (emacs-window-set-window-buffer window buffer)
           (emacs-window-set-window-start window 1)
           (emacs-window-set-window-point window 1)
           (let ((matrix (emacs-redisplay-redisplay-window handle window)))
             (setq branches nil)
             (with-current-buffer buffer
               (goto-char (point-min))
               (search-forward "closing\"")
               (backward-char 1)
               (delete-char 1))
             (emacs-window-set-window-point
              window (with-current-buffer buffer (point)))
             (setq matrix (emacs-redisplay-redisplay-window handle window))
             (should (memq (car branches) '(incremental rebuild)))
             (setq branches nil
                   matrix (gui-incremental--force-full-equivalent
                           handle window buffer matrix))
             (should (eq (car branches) 'rebuild))))
       (when (buffer-live-p buffer) (kill-buffer buffer))))))

(ert-deftest gui-incremental/org-folded-and-adjacent-edits-match-full-rebuild ()
  "Edits in a folded body and beside its heading agree with full layout."
  (require 'org)
  (gui-incremental--world
   (let* ((buffer (generate-new-buffer " *r43-org-fold-splice*"))
          (window (emacs-window-selected-window))
          (handle (emacs-redisplay-init))
          (branches nil)
          (emacs-redisplay-paint-mode-line-p nil)
          (emacs-redisplay-window-branch-hook
           (lambda (_window branch) (push branch branches))))
     (unwind-protect
         (progn
           (setf (emacs-window-total-cols window) 40
                 (emacs-window-total-lines window) 8)
           (with-current-buffer buffer
             (insert "* Parent heading\n** Folded child heading\n")
             (dotimes (index 10)
               (insert (format "Hidden body row %02d.\n" index)))
             (insert "* Next heading\n")
             (org-mode)
             (org-show-all)
             (goto-char (point-min))
             (org-cycle)
             (goto-char (point-min))
             (setq-local mode-line-format nil header-line-format nil))
           (emacs-window-set-window-buffer window buffer)
           (emacs-window-set-window-start window 1)
           (emacs-window-set-window-point window 1)
           (let ((matrix (emacs-redisplay-redisplay-window handle window)))
             (setq branches nil)
             (with-current-buffer buffer
               (goto-char (point-min))
               (search-forward "Hidden body row 04")
               (backward-char (length "Hidden body row 04"))
               (insert "X"))
             (emacs-window-set-window-point
              window (with-current-buffer buffer (point)))
             (setq matrix (emacs-redisplay-redisplay-window handle window))
             (should (memq (car branches) '(hidden-insert incremental rebuild)))
             (setq branches nil
                   matrix (gui-incremental--force-full-equivalent
                           handle window buffer matrix))
             (should (eq (car branches) 'rebuild))
             (setq branches nil)
             (with-current-buffer buffer
               (goto-char (point-min))
               (search-forward "Parent heading")
               (insert "X"))
             (emacs-window-set-window-point
              window (with-current-buffer buffer (point)))
             (setq matrix (emacs-redisplay-redisplay-window handle window))
             (should (memq (car branches) '(incremental rebuild)))
             (setq branches nil
                   matrix (gui-incremental--force-full-equivalent
                           handle window buffer matrix))
             (should (eq (car branches) 'rebuild))))
       (when (buffer-live-p buffer) (kill-buffer buffer))))))

(ert-deftest gui-incremental/window-start-and-end-edits-match-full-rebuild ()
  "Edits on viewport edges take the safe path and match a full layout."
  (gui-incremental--world
   (let* ((buffer (generate-new-buffer " *r43-window-edge-splice*"))
          (window (emacs-window-selected-window))
          (handle (emacs-redisplay-init))
          (branches nil)
          (emacs-redisplay-paint-mode-line-p nil)
          (emacs-redisplay-window-branch-hook
           (lambda (_window branch) (push branch branches))))
     (unwind-protect
         (progn
           (setf (emacs-window-total-cols window) 32
                 (emacs-window-total-lines window) 8)
           (with-current-buffer buffer
             (dotimes (index 24)
               (insert (format "edge-%02d alpha beta\n" index)))
             (setq mode-line-format nil header-line-format nil
                   font-lock-mode t jit-lock-mode t)
             (buffer-enable-undo)
             (goto-char (point-min)))
           (emacs-window-set-window-buffer window buffer)
           (emacs-window-set-window-start window 1)
           (emacs-window-set-window-point window 1)
           (let ((matrix (emacs-redisplay-redisplay-window handle window)))
             (setq branches nil)
             (with-current-buffer buffer
               (goto-char (point-min))
               (insert "S"))
             (emacs-window-set-window-point window 2)
             (setq matrix (emacs-redisplay-redisplay-window handle window))
             (should (memq (car branches) '(visible-insert rebuild)))
             (setq branches nil
                   matrix (gui-incremental--force-full-equivalent
                           handle window buffer matrix))
             (should (eq (car branches) 'rebuild))
             (setq branches nil)
             (let ((edge (emacs-window-window-parameter
                          window 'emacs-redisplay-window-end)))
               (with-current-buffer buffer
                 (goto-char edge)
                 (insert "E"))
               (emacs-window-set-window-point window (1+ edge)))
             (setq matrix (emacs-redisplay-redisplay-window handle window))
             (should (eq (car branches) 'rebuild))
             (setq branches nil
                   matrix (gui-incremental--force-full-equivalent
                           handle window buffer matrix))
             (should (eq (car branches) 'rebuild))))
       (when (buffer-live-p buffer) (kill-buffer buffer))))))

(ert-deftest gui-incremental/frame-line-cache-uses-cursor-point ()
  "A cursor snapshot remains reusable after WINDOW's stored point catches up."
  (gui-incremental--world
   (let* ((buffer (generate-new-buffer " *mode-line-cursor-point-cache*"))
          (window (emacs-window-selected-window))
          (emacs-redisplay--xcb-window-p t)
          (emacs-redisplay--frame-line-span-cache nil)
          (gui-incremental--mode-line-frame-eval-count 0))
     (unwind-protect
         (progn
           (with-current-buffer buffer
             (insert "first line\nsecond line\n")
             (setq-local mode-line-format
                         '(:eval
                           (number-to-string
                            (cl-incf gui-incremental--mode-line-frame-eval-count)))))
           (emacs-window-set-window-buffer window buffer)
           (emacs-window-set-window-start window 1)
           (emacs-window-set-window-point window 1)
           (let ((first (emacs-redisplay--snapshot-line-spans
                         window buffer 80 nil 8)))
             (should (= 1 gui-incremental--mode-line-frame-eval-count))
             (emacs-window-set-window-point window 8)
             (should
              (equal first (emacs-redisplay--snapshot-line-spans
                            window buffer 80)))
             (should (= 1 gui-incremental--mode-line-frame-eval-count))))
       (when (buffer-live-p buffer) (kill-buffer buffer))))))

(defvar nelisp-gui-pango--mode-line-run nil)

(ert-deftest gui-incremental/pango-reuses-shaped-mode-line-run-across-frames ()
  "Full paints may clear row layouts without reshaping a stable mode run."
  (let* ((renderer (make-vector 15 nil))
         (nelisp-gui-pango--mode-line-run t)
         (nelisp-gui-pango-font "Default")
         (nelisp-gui-pango--default-font "Default")
         (nelisp-gui-pango--realized-font-size 12.0)
         (shape-count 0)
         (layout-count 0))
    (aset renderer 2 'base-layout)
    (aset renderer 3 'font-description)
    (aset renderer 11 (make-vector 4 nil))
    (aset renderer 14 (vector (make-hash-table :test #'equal) 0))
    (cl-letf (((symbol-function 'nelisp-gui-pango--font-family-runs)
               (lambda (&rest _) nil))
              ((symbol-function 'nelisp-gui-pango--font)
               (lambda (&rest _) 'font-description))
              ((symbol-function 'nelisp-gui-pango--text)
               (lambda (&rest _) (setq shape-count (1+ shape-count))))
              ((symbol-function 'nelisp-gui-pango--set-font-family-runs)
               (lambda (&rest _) nil))
              ((symbol-function 'nelisp-gui-pango--families)
               (lambda (&rest _) nil))
              ((symbol-function 'nelisp-gui-pango--size)
               (lambda (&rest _) '(12 . 24)))
              ((symbol-function 'nelisp-gui-xcb-call)
               (lambda (name &rest _args)
                 (pcase name
                   ("pango_layout_copy"
                    (setq layout-count (1+ layout-count))
                    (intern (format "r42-layout-%d" layout-count)))
                   ("pango_layout_get_unknown_glyphs_count" 0)
                   ("pango_layout_get_baseline" 12288)
                   ((or "pango_layout_set_font_description" "g_object_unref") nil)
                   (_ (ert-fail (format "unexpected Pango call: %s" name)))))))
      (nelisp-gui-pango--layout renderer "stable mode" nil 0 17)
      (should (= 1 shape-count))
      ;; The normal full-paint clear releases origin layouts. The independent
      ;; mode-line content cache must retain its own layout reference.
      (nelisp-gui-pango--clear-layouts renderer)
      (nelisp-gui-pango--layout renderer "stable mode" nil 24 0)
      (should (= 1 shape-count)))))

(ert-deftest gui-incremental/source-insert-rebuilds-only-the-changed-line ()
  "A safe single-character insert retokenizes its source line only."
  (gui-incremental--world
   (let ((buffer (generate-new-buffer " *redisplay-source-insert-cache*"))
         (window (emacs-window-selected-window))
         (build-lengths nil)
         (original-build (symbol-function 'emacs-redisplay--source-entries-build)))
     (unwind-protect
         (progn
           (with-current-buffer buffer
             (insert "alpha row\nbeta gamma delta\nthird row\nfourth row\nfifth row\n")
             (goto-char (+ (point-min) 17)))
           (emacs-window-set-window-buffer window buffer)
           (cl-letf (((symbol-function 'emacs-redisplay--standard-buffer-p)
                      (lambda (_buffer) t))
                     ((symbol-function 'emacs-redisplay--source-entries-build)
                      (lambda (window text start end width buffer overlays)
                        (push (length text) build-lengths)
                        (funcall original-build window text start end width buffer overlays))))
             (let* ((start 1)
                    (old-end (with-current-buffer buffer (point-max)))
                    (old-text (with-current-buffer buffer
                                (buffer-substring-no-properties start old-end)))
                    (old-rows (emacs-redisplay--source-entries
                               window old-text start old-end 8 buffer nil)))
               (setq build-lengths nil)
               (with-current-buffer buffer (insert "X"))
               (let* ((end (with-current-buffer buffer (point-max)))
                      (text (with-current-buffer buffer
                              (buffer-substring-no-properties start end)))
                      (incremental (emacs-redisplay--source-entries
                                    window text start end 8 buffer nil))
                      (incremental-lengths (nreverse build-lengths)))
                 (should old-rows)
                 (should (= (length incremental-lengths) 1))
                 (should (< (car incremental-lengths) (length text)))
                 (emacs-window-set-window-parameter
                  window 'emacs-redisplay-source-cache nil)
                 (let ((full (emacs-redisplay--source-entries
                              window text start end 8 buffer nil)))
                   (should (= (length incremental) (length full)))
                   (cl-loop for actual in incremental
                            for expected in full
                            for actual-delta = (or (nth 5 actual) 0)
                            do
                            (should
                             (equal (list (nth 1 actual) (nth 2 actual)
                                          (nth 3 actual) (nth 4 actual)
                                          (nth 6 actual) (nth 7 actual)
                                          (nth 8 actual))
                                    (list (nth 1 expected) (nth 2 expected)
                                          (nth 3 expected) (nth 4 expected)
                                          (nth 6 expected) (nth 7 expected)
                                          (nth 8 expected))))
                            (should
                             (equal
                              (emacs-redisplay--row-input-key
                               (car actual) (- (nth 1 actual) actual-delta))
                              (emacs-redisplay--row-input-key
                               (car expected) (nth 1 expected))))))))))
       (when (buffer-live-p buffer) (kill-buffer buffer))))))

(ert-deftest gui-incremental/mode-line-glyph-cache-reuses-spans ()
  "Repeated lines reuse the row, and changed runs reshape only their spans."
  (let ((emacs-redisplay--formatted-line-glyph-cache
         (make-hash-table :test #'equal))
        (emacs-redisplay--formatted-line-span-glyph-cache
         (make-hash-table :test #'equal))
        (emacs-redisplay--face-generation 10)
        (emacs-redisplay--line-face-generation 10)
        (calls 0))
    (let ((original (symbol-function 'emacs-redisplay--format-line-span-glyphs)))
      (cl-letf (((symbol-function 'emacs-redisplay--format-line-span-glyphs)
                 (lambda (&rest args)
                   (setq calls (1+ calls))
                   (apply original args))))
        (let* ((spans '(("prefix " . mode-line) ("10" . mode-line)
                        (" suffix" . mode-line)))
               (first (emacs-redisplay--cached-format-line-glyphs
                       "ignored" nil 80 'mode-line spans))
               (again (emacs-redisplay--cached-format-line-glyphs
                       "ignored" nil 80 'mode-line spans))
               (reference (emacs-redisplay--format-line-glyphs
                           "ignored" nil 80 'mode-line spans)))
          (should (= calls 3))
          (should (eq first again))
          (should
           (equal
            (mapcar (lambda (glyph)
                      (and glyph
                           (list (emacs-redisplay-glyph-char glyph)
                                 (emacs-redisplay-glyph-width glyph)
                                 (emacs-redisplay-glyph-face glyph)
                                 (emacs-redisplay-glyph-realized-face glyph)
                                 (emacs-redisplay-glyph-mouse-face glyph))))
                    (append first nil))
            (mapcar (lambda (glyph)
                      (and glyph
                           (list (emacs-redisplay-glyph-char glyph)
                                 (emacs-redisplay-glyph-width glyph)
                                 (emacs-redisplay-glyph-face glyph)
                                 (emacs-redisplay-glyph-realized-face glyph)
                                 (emacs-redisplay-glyph-mouse-face glyph))))
                    (append reference nil))))
          (let* ((changed '(("prefix " . mode-line) ("9" . mode-line)
                            (" suffix" . mode-line)))
                 (updated (emacs-redisplay--cached-format-line-glyphs
                           "ignored" nil 80 'mode-line changed))
                 (updated-again (emacs-redisplay--cached-format-line-glyphs
                                "ignored" nil 80 'mode-line changed)))
            (should (= calls 4))
            (should (eq updated updated-again))
            (should-not (eq first updated))
            (let ((emacs-redisplay--line-face-generation 11))
              (should-not
               (eq updated
                   (emacs-redisplay--cached-format-line-glyphs
                    "ignored" nil 80 'mode-line changed)))
              (should (= calls 7)))))))))

(defun gui-incremental--row-signatures (matrix)
  "Return row text, faces, and absolute source positions from MATRIX."
  (cl-loop for row across (emacs-redisplay-glyph-matrix-rows matrix)
           collect
           (list (emacs-redisplay-glyph-row-text row)
                 (emacs-redisplay-glyph-row-start-pos row)
                 (emacs-redisplay-glyph-row-end-pos row)
                 (emacs-redisplay-glyph-row-continuation-p row)
                 (cl-loop for index below (emacs-redisplay-glyph-row-used row)
                          for glyph = (aref (emacs-redisplay-glyph-row-glyphs row)
                                            index)
                          collect
                          (and glyph
                               (list (emacs-redisplay-glyph-char glyph)
                                     (emacs-redisplay-glyph-realized-face glyph)
                                     (emacs-redisplay--effective-buf-pos row glyph)
                                     (emacs-redisplay-glyph-width glyph)
                                     (emacs-redisplay-glyph-display-spec glyph)))))))

(defun gui-incremental--force-full-equivalent (handle window buffer matrix)
  "Force a full rebuild and assert that MATRIX's visible rows are unchanged."
  (let ((incremental (gui-incremental--row-signatures matrix)))
    (emacs-redisplay-mark-window-dirty handle window)
    (emacs-window-set-window-parameter
     window 'emacs-redisplay-source-cache nil)
    (with-current-buffer buffer
      (setq emacs-redisplay--edit-region nil))
    (let ((full (emacs-redisplay-redisplay-window handle window)))
      (should (equal incremental (gui-incremental--row-signatures full)))
      full)))

(ert-deftest gui-incremental/edited-matrix-matches-forced-full-rebuild ()
  "Bounded edits preserve the same rows as an independent full rebuild."
  (gui-incremental--world
   (let* ((buffer (generate-new-buffer " *r43-incremental-equivalence*"))
          (window (emacs-window-selected-window))
          (handle (emacs-redisplay-init))
          (branches nil)
          (emacs-redisplay-paint-mode-line-p nil)
          (emacs-redisplay-window-branch-hook
           (lambda (_window branch) (push branch branches))))
     (unwind-protect
         (progn
           (setf (emacs-window-total-cols window) 32
                 (emacs-window-total-lines window) 8)
           (with-current-buffer buffer
             (dotimes (index 24)
               (insert (format "row-%02d alpha beta gamma\n" index)))
             (setq mode-line-format nil header-line-format nil
                   font-lock-mode t jit-lock-mode t)
             (buffer-enable-undo)
             (setq buffer-undo-list nil)
             (goto-char (point-min)))
           (emacs-window-set-window-buffer window buffer)
           (emacs-window-set-window-start window 1)
           (emacs-window-set-window-point window 1)
           (let ((matrix (emacs-redisplay-redisplay-window handle window)))
             (should (eq (car branches) 'rebuild))
             (setq branches nil)
             (let ((edit-position
                    (with-current-buffer buffer
                      (goto-char (point-min))
                      (forward-line 3)
                      (forward-char 4)
                      (point))))
               (with-current-buffer buffer
                 (goto-char edit-position)
                 (insert "X"))
               (emacs-window-set-window-point window (1+ edit-position))
               (setq matrix (emacs-redisplay-redisplay-window handle window))
               (should (eq (car branches) 'incremental))
               (setq branches nil
                     matrix (gui-incremental--force-full-equivalent
                             handle window buffer matrix))
               (should (eq (car branches) 'rebuild))
               (setq branches nil)
               (with-current-buffer buffer
                 (goto-char edit-position)
                 (delete-char 1))
               (emacs-window-set-window-point window edit-position)
               (setq matrix (emacs-redisplay-redisplay-window handle window))
               (should (eq (car branches) 'incremental))
               (setq branches nil
                     matrix (gui-incremental--force-full-equivalent
                             handle window buffer matrix))
               (should (eq (car branches) 'rebuild))
               ;; Newline edits and a three-line paste change the visual row
               ;; count, so they must take the guarded full path and agree.
               (let ((newline-position
                      (with-current-buffer buffer
                        (goto-char (point-min))
                        (forward-line 5)
                        (forward-char 6)
                        (point))))
                 (setq branches nil)
                 (with-current-buffer buffer
                   (goto-char newline-position)
                   (insert "\n"))
                 (emacs-window-set-window-point window (1+ newline-position))
                 (setq matrix (emacs-redisplay-redisplay-window handle window))
                 (should (eq (car branches) 'rebuild))
                 (setq branches nil
                       matrix (gui-incremental--force-full-equivalent
                               handle window buffer matrix))
                 (should (eq (car branches) 'rebuild))
                 (setq branches nil)
                 (with-current-buffer buffer
                   (goto-char newline-position)
                   (delete-char 1))
                 (emacs-window-set-window-point window newline-position)
                 (setq matrix (emacs-redisplay-redisplay-window handle window))
                 (should (eq (car branches) 'rebuild))
                 (setq branches nil
                       matrix (gui-incremental--force-full-equivalent
                               handle window buffer matrix))
                 (should (eq (car branches) 'rebuild)))
               (let ((paste-position
                      (with-current-buffer buffer
                        (goto-char (point-min))
                        (forward-line 8)
                        (forward-char 4)
                        (point))))
                 (setq branches nil)
                 (with-current-buffer buffer
                   (goto-char paste-position)
                   (insert "three\nline\npaste"))
                 (emacs-window-set-window-point window (+ paste-position 16))
                 (setq matrix (emacs-redisplay-redisplay-window handle window))
                 (should (eq (car branches) 'rebuild))
                 (setq branches nil
                       matrix (gui-incremental--force-full-equivalent
                               handle window buffer matrix))
                 (should (eq (car branches) 'rebuild)))
               ;; Undo is another ordinary bounded edit and must converge to
               ;; the same rows after a forced full layout.
               (let ((undo-position
                      (with-current-buffer buffer
                        (goto-char (point-min))
                        (forward-line 11)
                        (forward-char 3)
                        (point))))
                 (setq branches nil)
                 (with-current-buffer buffer
                   (undo-boundary)
                   (goto-char undo-position)
                   (insert "U")
                   (undo-boundary))
                 (emacs-window-set-window-point window (1+ undo-position))
                 (setq matrix (emacs-redisplay-redisplay-window handle window))
                 (should (eq (car branches) 'incremental))
                 (setq branches nil
                       matrix (gui-incremental--force-full-equivalent
                               handle window buffer matrix))
                 (should (eq (car branches) 'rebuild))
                 (setq branches nil)
                 (with-current-buffer buffer
                   (undo-boundary)
                   (undo 1)
                   (undo-boundary))
                 (emacs-window-set-window-point window undo-position)
                 (setq matrix (emacs-redisplay-redisplay-window handle window))
                 (should (memq (car branches) '(incremental rebuild)))
                 (setq branches nil
                       matrix (gui-incremental--force-full-equivalent
                               handle window buffer matrix))
                 (should (eq (car branches) 'rebuild)))
               ;; Text display properties and overlay before-strings decorate
               ;; only the dirty source slice; their glyph rows still match a
               ;; fresh viewport layout.
               (emacs-window-set-window-start window 1)
               (emacs-window-set-window-point window 1)
               (emacs-redisplay-mark-window-dirty handle window)
               (setq branches nil
                     matrix (emacs-redisplay-redisplay-window handle window))
               (should (eq (car branches) 'rebuild))
               (let ((display-position
                      (with-current-buffer buffer
                        (goto-char (point-min))
                        (forward-line 4)
                        (forward-char 4)
                        (point))))
                 (with-current-buffer buffer
                   (put-text-property display-position (1+ display-position)
                                      'display "D"))
                 (emacs-redisplay-mark-window-dirty handle window)
                 (setq branches nil
                       matrix (emacs-redisplay-redisplay-window handle window))
                 (should (eq (car branches) 'rebuild))
                 (setq branches nil)
                 (with-current-buffer buffer
                   (goto-char (+ display-position 2))
                   (insert "Y"))
                 (emacs-window-set-window-point window (+ display-position 3))
                 (setq matrix (emacs-redisplay-redisplay-window handle window))
                 (should (eq (car branches) 'incremental))
                 (setq branches nil
                       matrix (gui-incremental--force-full-equivalent
                               handle window buffer matrix))
                 (should (eq (car branches) 'rebuild)))
               (let* ((overlay-position
                       (with-current-buffer buffer
                         (goto-char (point-min))
                         (forward-line 6)
                         (forward-char 3)
                         (point)))
                      (overlay (make-overlay overlay-position
                                             (+ overlay-position 5) buffer)))
                 (overlay-put overlay 'before-string
                              (propertize "<" 'face 'bold))
                 (emacs-redisplay-mark-window-dirty handle window)
                 (setq branches nil
                       matrix (emacs-redisplay-redisplay-window handle window))
                 (should (eq (car branches) 'rebuild))
                 (setq branches nil)
                 (with-current-buffer buffer
                   (goto-char (+ overlay-position 2))
                   (insert "Z"))
                 (emacs-window-set-window-point window (+ overlay-position 3))
                 (setq matrix (emacs-redisplay-redisplay-window handle window))
                 (should (eq (car branches) 'incremental))
                 (setq branches nil
                       matrix (gui-incremental--force-full-equivalent
                               handle window buffer matrix))
                 (should (eq (car branches) 'rebuild))))))
       (when (buffer-live-p buffer) (kill-buffer buffer))))))

(ert-deftest gui-incremental/r44-org-folded-row-aligned-edits-match-full-rebuild ()
  "Edits in, before, and after an Org row spanning hidden text stay equivalent."
  (require 'org)
  (dolist (style '(overlays text-properties))
    (gui-incremental--world
     (let* ((buffer (generate-new-buffer " *r44-org-row-splice*"))
            (window (emacs-window-selected-window))
            (handle (emacs-redisplay-init))
            (branches nil)
            (emacs-redisplay-paint-mode-line-p nil)
            (emacs-redisplay-window-branch-hook
             (lambda (_window branch) (push branch branches))))
       (unwind-protect
           (progn
             (setf (emacs-window-total-cols window) 32
                   (emacs-window-total-lines window) 12)
             (with-current-buffer buffer
               (insert "* Intro\n* Context\n* Parent title\n** Folded target\n")
               (dotimes (index 12)
                 (insert (format "Hidden body row %02d.\n" index)))
               (insert "* After folded body\n")
               (dotimes (index 12)
                 (insert (format "* Tail %02d\n" index)))
               (let ((org-fold-core-style style))
                 (org-mode))
               (org-show-all)
               (setq-local mode-line-format nil header-line-format nil)
               (goto-char (point-min))
               (search-forward "** Folded target")
               (beginning-of-line)
               (org-cycle)
               (buffer-enable-undo)
               (setq buffer-undo-list nil)
               (goto-char (point-min)))
             (emacs-window-set-window-buffer window buffer)
             (emacs-window-set-window-start window 1)
             (emacs-window-set-window-point window 1)
             (let* ((matrix (emacs-redisplay-redisplay-window handle window))
                    (body-start (with-current-buffer buffer
                                  (save-excursion
                                    (goto-char (point-min))
                                    (search-forward "Hidden body row 00")
                                    (match-beginning 0))))
                    (fold-row
                     (cl-find-if
                      (lambda (row)
                        (string-match-p "Folded target"
                                        (emacs-redisplay-glyph-row-text row)))
                      (append (emacs-redisplay-glyph-matrix-rows matrix) nil))))
               (should (get-char-property body-start 'invisible buffer))
               (should fold-row)
               (should (> (emacs-redisplay-glyph-row-end-pos fold-row)
                          body-start))
               (let ((edit-position
                      (with-current-buffer buffer
                        (save-excursion
                          (goto-char (point-min))
                          (search-forward "Folded target")
                          (- (point) (length "target"))))))
                 (setq branches nil)
                 (with-current-buffer buffer
                   (goto-char edit-position)
                   (undo-boundary)
                   (insert "X")
                   (undo-boundary))
                 (emacs-window-set-window-point
                  window (with-current-buffer buffer (point)))
                 (setq matrix (emacs-redisplay-redisplay-window handle window))
                 (should (memq (car branches) '(visible-insert incremental rebuild)))
                 (setq branches nil
                       matrix (gui-incremental--force-full-equivalent
                               handle window buffer matrix))
                 (should (eq (car branches) 'rebuild))
                 (setq branches nil)
                 (with-current-buffer buffer
                   (goto-char edit-position)
                   (undo-boundary)
                   (undo 1)
                   (undo-boundary))
                 (emacs-window-set-window-point
                  window (with-current-buffer buffer (point)))
                 (setq matrix (emacs-redisplay-redisplay-window handle window))
                 (should (memq (car branches) '(incremental rebuild)))
                 (setq branches nil
                       matrix (gui-incremental--force-full-equivalent
                               handle window buffer matrix))
                 (should (eq (car branches) 'rebuild))
                 ;; Deleting visible text in the folded heading must exercise
                 ;; the row-aligned incremental splice rather than IR:9.
                 (setq branches nil)
                 (with-current-buffer buffer
                   (goto-char edit-position)
                   (delete-char 1))
                 (emacs-window-set-window-point
                  window (with-current-buffer buffer (point)))
                 (setq matrix (emacs-redisplay-redisplay-window handle window))
                 (should (eq (car branches) 'incremental))
                 (setq branches nil
                       matrix (gui-incremental--force-full-equivalent
                               handle window buffer matrix))
                 (should (eq (car branches) 'rebuild)))
               (dolist (heading '("After folded body" "Parent title"))
                 (setq branches nil)
                 (let ((position
                        (with-current-buffer buffer
                          (save-excursion
                            (goto-char (point-min))
                            (search-forward heading)
                            (- (point) (length heading))))))
                   (with-current-buffer buffer
                     (goto-char position)
                     (insert "X"))
                   (emacs-window-set-window-point
                    window (with-current-buffer buffer (point)))
                   (setq matrix (emacs-redisplay-redisplay-window handle window))
                   (should (memq (car branches) '(incremental rebuild)))
                   (setq branches nil
                         matrix (gui-incremental--force-full-equivalent
                                 handle window buffer matrix))
                   (should (eq (car branches) 'rebuild))))))
         (when (buffer-live-p buffer) (kill-buffer buffer)))))))

(ert-deftest gui-incremental/r44-org-heading-end-newline-edits-and-undo-match-full-rebuild ()
  "Newline insertion, deletion, and undo at a folded heading end match full layout."
  (require 'org)
  (dolist (style '(overlays text-properties))
    (gui-incremental--world
     (let* ((buffer (generate-new-buffer " *r44-org-newline-splice*"))
            (window (emacs-window-selected-window))
            (handle (emacs-redisplay-init))
            (branches nil)
            (emacs-redisplay-window-branch-hook
             (lambda (_window branch) (push branch branches))))
       (unwind-protect
           (progn
             (setf (emacs-window-total-cols window) 32
                   (emacs-window-total-lines window) 12)
             (with-current-buffer buffer
               (insert "* Intro\n* Parent\n** Folded target\n")
               (dotimes (index 8)
                 (insert (format "Hidden newline body %02d.\n" index)))
               (insert "* After\n* Tail one\n* Tail two\n* Tail three\n")
               (dotimes (index 20)
                 (insert (format "* Tail extra %02d\n" index)))
               (let ((org-fold-core-style style))
                 (org-mode))
               (org-show-all)
               (setq-local mode-line-format nil header-line-format nil
                           font-lock-mode nil jit-lock-mode nil)
               (goto-char (point-min))
               (search-forward "** Folded target")
               (beginning-of-line)
               (org-cycle)
               (buffer-enable-undo)
               (setq buffer-undo-list nil)
               (goto-char (point-min)))
             (emacs-window-set-window-buffer window buffer)
             (emacs-window-set-window-start window 1)
             (emacs-window-set-window-point window 1)
             (let* ((matrix (emacs-redisplay-redisplay-window handle window))
                    (newline-position
                     (with-current-buffer buffer
                       (save-excursion
                         (goto-char (point-min))
                         (search-forward "Folded target")
                         (line-end-position)))))
               (setq branches nil)
               (with-current-buffer buffer
                 (goto-char newline-position)
                 (undo-boundary)
                 (insert "\n")
                 (undo-boundary))
               (emacs-window-set-window-point window 1)
               (setq matrix (emacs-redisplay-redisplay-window handle window))
               (should (memq (car branches) '(incremental rebuild)))
               (setq branches nil
                     matrix (gui-incremental--force-full-equivalent
                             handle window buffer matrix))
               (should (eq (car branches) 'rebuild))
               (setq branches nil)
               (with-current-buffer buffer
                 (goto-char newline-position)
                 (undo-boundary)
                 (delete-char 1)
                 (undo-boundary))
               (emacs-window-set-window-point window 1)
               (setq matrix (emacs-redisplay-redisplay-window handle window))
               (should (memq (car branches) '(incremental rebuild)))
               (setq branches nil
                     matrix (gui-incremental--force-full-equivalent
                             handle window buffer matrix))
               (should (eq (car branches) 'rebuild))
               (setq branches nil)
               (with-current-buffer buffer
                 (undo-boundary)
                 (undo 1)
                 (undo-boundary))
               (emacs-window-set-window-point window 1)
               (setq matrix (emacs-redisplay-redisplay-window handle window))
               (should (memq (car branches) '(incremental rebuild)))
               (setq branches nil
                     matrix (gui-incremental--force-full-equivalent
                             handle window buffer matrix))
               (should (eq (car branches) 'rebuild))))
         (when (buffer-live-p buffer) (kill-buffer buffer)))))))

(ert-deftest gui-incremental/r44-outline-overlay-ellipsis-row-matches-full-rebuild ()
  "Outline ellipsis rows and adjacent edits match a full layout."
  (require 'outline)
  (gui-incremental--world
   (let* ((buffer (generate-new-buffer " *r44-outline-row-splice*"))
          (window (emacs-window-selected-window))
          (handle (emacs-redisplay-init))
          (branches nil)
          (emacs-redisplay-window-branch-hook
           (lambda (_window branch) (push branch branches))))
     (unwind-protect
         (progn
           (setf (emacs-window-total-cols window) 32
                 (emacs-window-total-lines window) 10)
           (with-current-buffer buffer
             (insert "* Intro\n* Parent\n* Folded outline\n")
             (dotimes (index 8)
               (insert (format "Hidden outline row %02d.\n" index)))
             (insert "* After outline\n* Tail one\n* Tail two\n* Tail three\n")
             (outline-mode)
             (setq-local outline-ellipsis "..."
                         buffer-invisibility-spec '((outline . t))
                         mode-line-format nil header-line-format nil)
             (let ((body-start (save-excursion
                                 (goto-char (point-min))
                                 (search-forward "Hidden outline row 00")
                                 (match-beginning 0))))
               (overlay-put (make-overlay body-start (point-max) buffer)
                            'invisible 'outline))
             (goto-char (point-min)))
           (emacs-window-set-window-buffer window buffer)
           (emacs-window-set-window-start window 1)
           (emacs-window-set-window-point window 1)
           (let* ((matrix (emacs-redisplay-redisplay-window handle window))
                  (body-start
                   (with-current-buffer buffer
                     (save-excursion
                       (goto-char (point-min))
                       (search-forward "Hidden outline row 00")
                       (match-beginning 0))))
                  (row-texts
                   (mapcar #'emacs-redisplay-glyph-row-text
                           (append (emacs-redisplay-glyph-matrix-rows matrix) nil))))
             (should (get-char-property body-start 'invisible buffer))
             (should (cl-some (lambda (text) (string-match-p "\\.\\.\\." text))
                              row-texts))
             (let ((edit-position
                    (with-current-buffer buffer
                      (save-excursion
                        (goto-char (point-min))
                        (search-forward "Folded outline")
                        (- (point) (length "outline"))))))
               (setq branches nil)
               (with-current-buffer buffer
                 (goto-char edit-position)
                 (delete-char 1))
               (emacs-window-set-window-point
                window (with-current-buffer buffer (point)))
               (setq matrix (emacs-redisplay-redisplay-window handle window))
               (should (eq (car branches) 'incremental))
               (setq branches nil
                     matrix (gui-incremental--force-full-equivalent
                             handle window buffer matrix))
               (should (eq (car branches) 'rebuild)))))
       (when (buffer-live-p buffer) (kill-buffer buffer))))))

(ert-deftest gui-incremental/r44-wrapped-line-next-to-fold-matches-full-rebuild ()
  "A long wrapped line beside a fold keeps its source rows equivalent."
  (require 'org)
  (gui-incremental--world
   (let* ((buffer (generate-new-buffer " *r44-wrapped-fold-row*"))
          (window (emacs-window-selected-window))
          (handle (emacs-redisplay-init))
          (branches nil)
          (emacs-redisplay-window-branch-hook
           (lambda (_window branch) (push branch branches))))
     (unwind-protect
         (progn
           (setf (emacs-window-total-cols window) 80
                 (emacs-window-total-lines window) 12)
           (with-current-buffer buffer
             (insert "* Intro\n* Context\n"
                     (mapconcat #'identity
                                (make-list 3 "This long visible line wraps over multiple rows next to a fold")
                                " ")
                     "\n* Folded target\n")
             (dotimes (index 8)
               (insert (format "Hidden wrapped-fold body %02d.\n" index)))
             (insert "* After fold\n* Tail one\n* Tail two\n* Tail three\n")
             (let ((org-fold-core-style 'overlays))
               (org-mode))
             (org-show-all)
             (setq-local word-wrap t truncate-lines nil
                         mode-line-format nil header-line-format nil)
             (goto-char (point-min))
             (search-forward "* Folded target")
             (beginning-of-line)
             (org-cycle)
             (goto-char (point-min)))
           (emacs-window-set-window-buffer window buffer)
           (emacs-window-set-window-start window 1)
           (emacs-window-set-window-point window 1)
           (let* ((matrix (emacs-redisplay-redisplay-window handle window))
                  (rows (emacs-redisplay-glyph-matrix-rows matrix)))
             (should (cl-some #'emacs-redisplay-glyph-row-continuation-p
                              (append rows nil)))
             (let ((edit-position
                    (with-current-buffer buffer
                      (save-excursion
                        (goto-char (point-min))
                        (search-forward "long visible line")
                        (- (point) (length "visible"))))))
               (setq branches nil)
               (with-current-buffer buffer
                 (goto-char edit-position)
                 (insert "X"))
               (emacs-window-set-window-point
                window (with-current-buffer buffer (point)))
               (setq matrix (emacs-redisplay-redisplay-window handle window))
               (should (memq (car branches) '(incremental rebuild)))
               (setq branches nil
                     matrix (gui-incremental--force-full-equivalent
                             handle window buffer matrix))
               (should (eq (car branches) 'rebuild)))))
       (when (buffer-live-p buffer) (kill-buffer buffer))))))

(ert-deftest gui-incremental/r45-org-folded-heading-end-space-delete-undo-match-full ()
  "A plain space beside either Org fold style uses row alignment."
  (require 'org)
  (dolist (style '(overlays text-properties))
    (gui-incremental--world
     (let* ((buffer (generate-new-buffer " *r45-org-heading-end*"))
            (window (emacs-window-selected-window))
            (handle (emacs-redisplay-init))
            (branches nil)
            (emacs-redisplay-paint-mode-line-p nil)
            (emacs-redisplay-window-branch-hook
             (lambda (_window branch) (push branch branches))))
       (unwind-protect
           (progn
             (setf (emacs-window-total-cols window) 48
                   (emacs-window-total-lines window) 12)
             (with-current-buffer buffer
               (insert "* Intro\n* Parent\n** Folded heading end\n")
               (dotimes (index 10)
                 (insert (format "Hidden heading body %02d.\n" index)))
               (insert "* Tail one\n* Tail two\n* Tail three\n")
               (let ((org-fold-core-style style)) (org-mode))
               (org-show-all)
               (setq-local mode-line-format nil header-line-format nil
                           font-lock-mode nil jit-lock-mode nil)
               (goto-char (point-min))
               (search-forward "** Folded heading end")
               (beginning-of-line)
               (org-cycle)
               (buffer-enable-undo)
               (setq buffer-undo-list nil))
             (emacs-window-set-window-buffer window buffer)
             (emacs-window-set-window-start window 1)
             (emacs-window-set-window-point window 1)
             (let* ((matrix (emacs-redisplay-redisplay-window handle window))
                    (edit-position
                     (with-current-buffer buffer
                       (save-excursion
                         (goto-char (point-min))
                         (search-forward "** Folded heading end")
                         (line-end-position)))))
               (with-current-buffer buffer
                 (should (= (char-before edit-position) ?d))
                 (should (eq (char-after edit-position) ?\n))
                 (undo-boundary)
                 (goto-char edit-position)
                 (insert " ")
                 (undo-boundary))
               (emacs-window-set-window-point
                window (with-current-buffer buffer (point)))
               (setq branches nil)
               (cl-letf (((symbol-function 'emacs-redisplay--hidden-insert-only-p)
                          (lambda (&rest _) nil))
                         ((symbol-function 'emacs-redisplay--visible-row-insert-only-p)
                          (lambda (&rest _) nil)))
                 (setq matrix (emacs-redisplay-redisplay-window handle window)))
               (should (eq (car branches) 'incremental))
               (setq branches nil
                     matrix (gui-incremental--force-full-equivalent
                             handle window buffer matrix))
               (should (eq (car branches) 'rebuild))
               (with-current-buffer buffer
                 (goto-char (1+ edit-position))
                 (undo-boundary)
                 (delete-char -1)
                 (undo-boundary))
               (emacs-window-set-window-point
                window (with-current-buffer buffer (point)))
               (setq branches nil)
               (cl-letf (((symbol-function 'emacs-redisplay--hidden-insert-only-p)
                          (lambda (&rest _) nil))
                         ((symbol-function 'emacs-redisplay--visible-row-insert-only-p)
                          (lambda (&rest _) nil)))
                 (setq matrix (emacs-redisplay-redisplay-window handle window)))
               (should (eq (car branches) 'incremental))
               (setq branches nil
                     matrix (gui-incremental--force-full-equivalent
                             handle window buffer matrix))
               (should (eq (car branches) 'rebuild))
               (with-current-buffer buffer
                 (undo-boundary)
                 (undo 1)
                 (undo-boundary))
               (emacs-window-set-window-point
                window (with-current-buffer buffer (point)))
               (setq branches nil)
               (cl-letf (((symbol-function 'emacs-redisplay--hidden-insert-only-p)
                          (lambda (&rest _) nil))
                         ((symbol-function 'emacs-redisplay--visible-row-insert-only-p)
                          (lambda (&rest _) nil)))
                 (setq matrix (emacs-redisplay-redisplay-window handle window)))
               (should (eq (car branches) 'incremental))
               (setq branches nil
                     matrix (gui-incremental--force-full-equivalent
                             handle window buffer matrix))
               (should (eq (car branches) 'rebuild))))
         (when (buffer-live-p buffer) (kill-buffer buffer)))))))
