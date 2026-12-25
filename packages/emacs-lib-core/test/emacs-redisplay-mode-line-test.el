;;; emacs-redisplay-mode-line-test.el --- ERT for mode-line format (Doc 06 E2)  -*- lexical-binding: t; -*-

;;; Commentary:

;; Separate from emacs-redisplay-test.el so the expanded mode-line %-spec
;; coverage runs independently.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'emacs-redisplay)

(ert-deftest emacs-redisplay-mode-line-test/shared-defaults-and-local-nil ()
  (let ((buffer (nelisp-ec-generate-new-buffer "*plain-defaults*"))
        (sym (make-symbol "g2-default")))
    (unwind-protect
        (progn
          (set-default sym '("Shared default"))
          (should (equal (emacs-redisplay--mode-line-format-to-string sym buffer)
                         "Shared default"))
          (emacs-buffer-set-buffer-local-value sym buffer nil)
          (should (equal (emacs-redisplay--mode-line-format-to-string sym buffer) "")))
      (nelisp-ec-kill-buffer buffer))))

(ert-deftest emacs-redisplay-mode-line-test/coding-spec-follows-frame-kind ()
  "Only a terminal frame adds keyboard and terminal coding to %z, as in GNU."
  (let ((buffer (nelisp-ec-generate-new-buffer "*ml-coding*")))
    (unwind-protect
        (cl-letf (((symbol-function 'keyboard-coding-system) (lambda (&rest _) 'utf-8-unix))
                  ((symbol-function 'terminal-coding-system) (lambda (&rest _) 'utf-8-unix)))
          (emacs-buffer-set-buffer-local-value
           'buffer-file-coding-system buffer 'undecided-unix)
          (let ((emacs-redisplay--mode-line-window nil))
            (let ((emacs-redisplay--xcb-window-p t))
              (should (equal (emacs-redisplay--ml-escape ?z buffer 0) "-"))
              (should (equal (emacs-redisplay--ml-escape ?Z buffer 0) "-:")))
            (cl-letf (((symbol-function 'display-graphic-p) #'ignore))
              (let ((emacs-redisplay--xcb-window-p nil))
                (should (equal (emacs-redisplay--ml-escape ?z buffer 0) "UU-"))))))
      (nelisp-ec-kill-buffer buffer))))

(ert-deftest emacs-redisplay-mode-line-test/newline-boundary-cursor ()
  (let* ((matrix (emacs-redisplay--make-glyph-matrix
                  :height 3 :width 80
                  :rows (vector
                         (emacs-redisplay--make-glyph-row :start-pos 1 :end-pos 3 :glyphs [] :used 0)
                         (emacs-redisplay--make-glyph-row :start-pos 3 :end-pos 4 :glyphs [] :used 0)
                         (emacs-redisplay--make-glyph-row :start-pos 4 :end-pos 4 :glyphs [] :used 0)))))
    (should (equal (emacs-redisplay--cursor-for-point matrix 3) '(1 . 0)))
    (should (equal (emacs-redisplay--cursor-for-point matrix 4) '(2 . 0)))))

(ert-deftest emacs-redisplay-mode-line-test/format-specs ()
  "mode-line %l %c %p %n %% %b specs expand correctly (Doc 06 E2)."
  (let ((b (nelisp-ec-generate-new-buffer "*ml*")))
    (unwind-protect
        (progn
          (let ((nelisp-ec--current-buffer b))
            (nelisp-ec-insert "ab\ncd")
            (nelisp-ec-goto-char 5))
          (should (equal "L2 C1"
                         (emacs-redisplay--mode-line-format-to-string "L%l C%c" b)))
          (should (equal "*ml*"
                         (emacs-redisplay--mode-line-format-to-string "%b" b)))
          (should (equal "100%"
                         (emacs-redisplay--mode-line-format-to-string "100%%" b)))
          (should (equal ""
                         (emacs-redisplay--mode-line-format-to-string "%n" b)))
          (should (stringp
                   (emacs-redisplay--mode-line-format-to-string "%p" b))))
      (when (fboundp 'nelisp-ec-kill-buffer) (nelisp-ec-kill-buffer b)))))

(defun emacs-redisplay-mode-line-test--line-number-text (spans)
  "Return the sole rendered `%l' field in SPANS."
  (let ((locators (nth 6 spans)))
    (and (consp locators) (null (cdr locators))
         (aref (car locators) 5))))

(defun emacs-redisplay-mode-line-test--cursor-line-step
    (window buffer spans old-point new-point &optional preserve-anchor forbid-snapshot)
  "Refresh SPANS while rejecting counts outside WINDOW.
When PRESERVE-ANCHOR is non-nil, keep the cache written by the prior move.
When FORBID-SNAPSHOT is non-nil, fail if this cursor move needs a full snapshot."
  (let ((window-start (emacs-window-start window))
        (original (symbol-function 'emacs-redisplay--ml-count-newlines))
        (snapshot (symbol-function 'emacs-redisplay--snapshot-line-spans)))
    ;; Simulate the lost-anchor state that follows an edit/scroll.  A mode-line
    ;; snapshot still holds the correct previous `%l' value and should be the
    ;; local base for this cursor-only refresh.
    (unless preserve-anchor
      (setq emacs-redisplay--ml-line-cache-entries nil))
    (cl-letf (((symbol-function 'emacs-redisplay--ml-count-newlines)
               (lambda (start end)
                 (when (< (min start end) window-start)
                   (error "line count walked before window-start"))
                 (let ((count (funcall original start end)))
                   (when (> count (max 1 (emacs-window-total-lines window)))
                     (error "line count walked past the window"))
                   count)))
              ((symbol-function 'emacs-redisplay--snapshot-line-spans)
               (if forbid-snapshot
                   (lambda (&rest _args)
                     (error "cursor-only line refresh took a full snapshot"))
                 snapshot)))
      (emacs-redisplay--cursor-only-line-spans
       window buffer spans 80 old-point new-point))))

(ert-deftest emacs-redisplay-mode-line-test/cursor-line-count-uses-snapshot-after-edit-and-scroll ()
  "Keep `%l' correct after edits and scrolling without recounting from point-min."
  (let ((emacs-window--root nil) (emacs-window--selected nil)
        (emacs-window--id-counter 0))
    (with-temp-buffer
      (dotimes (_ 10000) (insert "row\n"))
      (setq-local mode-line-format "P%p L%l")
      (let* ((buffer (current-buffer))
             (window (emacs-window-selected-window))
             (emacs-redisplay--mode-line-window window)
             (line-start
              (save-excursion
                (goto-char (point-min))
                (forward-line 2199)
                (point)))
             (visible-start
              (save-excursion
                (goto-char (point-min))
                (forward-line 2099)
                (point))))
        (setf (emacs-window-buffer window) buffer)
        (setf (emacs-window-total-lines window) 120)
        (emacs-window-set-window-start window visible-start)
        (emacs-window-set-window-point window line-start)
        ;; Match first paint near point-max: it seeds a valid newline total,
        ;; which is the long-count fallback when the per-window anchor is lost.
        (let ((emacs-redisplay--ml-point-override (point-max)))
          (emacs-redisplay--ml-line buffer))
        (goto-char line-start)
        (let ((spans (emacs-redisplay--snapshot-line-spans
                      window buffer 80 nil line-start)))
          (should (equal "2200"
                         (emacs-redisplay-mode-line-test--line-number-text spans)))
          ;; Insert a newline at line 2200.  The cursor is now at the beginning
          ;; of the old line 2200, which has become line 2201.
          (insert "new\n")
          (let* ((point-after-edit (point))
                 (spans (emacs-redisplay--snapshot-line-spans
                         window buffer 80 spans point-after-edit))
                 (move-1 (save-excursion
                           (goto-char point-after-edit)
                           (forward-line -50)
                           (point)))
                 (spans-1 (emacs-redisplay-mode-line-test--cursor-line-step
                           window buffer spans point-after-edit move-1))
                 (move-2 (save-excursion
                           (goto-char move-1)
                           (forward-line -50)
                           (point)))
                 (spans-2 (emacs-redisplay-mode-line-test--cursor-line-step
                           window buffer spans-1 move-1 move-2)))
            (should (equal "2201"
                           (emacs-redisplay-mode-line-test--line-number-text spans)))
            (should (equal "2151"
                           (emacs-redisplay-mode-line-test--line-number-text spans-1)))
            (should (equal "2101"
                           (emacs-redisplay-mode-line-test--line-number-text spans-2))))
          ;; Scroll the viewport while keeping point on line 2301.  The next
          ;; two cursor moves must continue from the freshly painted `%l'.
          (let* ((scroll-point
                  (save-excursion
                    (goto-char (point-min))
                    (forward-line 2300)
                    (point)))
                 (scroll-start
                  (save-excursion
                    (goto-char (point-min))
                    (forward-line 2199)
                    (point))))
            (emacs-window-set-window-point window scroll-point)
            (goto-char scroll-point)
            (let ((scroll-spans
                   (emacs-redisplay--snapshot-line-spans
                    window buffer 80 nil scroll-point)))
              (should (equal "2301"
                             (emacs-redisplay-mode-line-test--line-number-text
                              scroll-spans)))
              (emacs-window-set-window-start window scroll-start)
              (let* ((painted-spans
                      (emacs-redisplay--snapshot-line-spans
                       window buffer 80 scroll-spans scroll-point))
                     (move-1 (save-excursion
                               (goto-char scroll-point)
                               (forward-line -50)
                               (point)))
                     (spans-1 (emacs-redisplay-mode-line-test--cursor-line-step
                               window buffer painted-spans scroll-point move-1))
                     (move-2 (save-excursion
                               (goto-char move-1)
                               (forward-line -50)
                               (point)))
                     (spans-2 (emacs-redisplay-mode-line-test--cursor-line-step
                               window buffer spans-1 move-1 move-2)))
                (should (equal "2301"
                               (emacs-redisplay-mode-line-test--line-number-text
                                painted-spans)))
                (should (equal "2251"
                               (emacs-redisplay-mode-line-test--line-number-text
                                spans-1)))
                (should (equal "2201"
                               (emacs-redisplay-mode-line-test--line-number-text
                                spans-2)))))))))))

(ert-deftest emacs-redisplay-mode-line-test/cursor-line-width-boundary-uses-fast-patch ()
  "Keep the fixed-width position field correct when `%l' shrinks from 1000 to 999."
  (let ((emacs-window--root nil) (emacs-window--selected nil)
        (emacs-window--id-counter 0))
    (with-temp-buffer
      (dotimes (_ 1005) (insert "row\n"))
      (setq-local line-number-mode t)
      (setq-local mode-line-format '((-3 "%p") (line-number-mode (6 " L%l"))))
      (let* ((buffer (current-buffer))
             (window (emacs-window-selected-window))
             (emacs-redisplay--mode-line-window window)
             (point-1001 (save-excursion
                           (goto-char (point-min))
                           (forward-line 1000)
                           (point)))
             (point-1000 (save-excursion
                           (goto-char (point-min))
                           (forward-line 999)
                           (point)))
             (point-999 (save-excursion
                          (goto-char (point-min))
                          (forward-line 998)
                          (point)))
             (visible-start (save-excursion
                              (goto-char (point-min))
                              (forward-line 899)
                              (point))))
        (setf (emacs-window-buffer window) buffer)
        (setf (emacs-window-total-lines window) 120)
        (emacs-window-set-window-start window visible-start)
        (emacs-window-set-window-point window point-1001)
        (emacs-window-set-window-parameter
         window 'emacs-redisplay-window-end (point-max))
        (let* ((spans-1001
                (emacs-redisplay--snapshot-line-spans
                 window buffer 80 nil point-1001))
               (spans-1000
                (emacs-redisplay-mode-line-test--cursor-line-step
                 window buffer spans-1001 point-1001 point-1000))
               (spans-999
                (emacs-redisplay-mode-line-test--cursor-line-step
                 window buffer spans-1000 point-1000 point-999 t t))
               (fresh-999
                (emacs-redisplay--snapshot-line-spans
                 window buffer 80 spans-999 point-999)))
          (should (equal "1001"
                         (emacs-redisplay-mode-line-test--line-number-text
                          spans-1001)))
          (should (equal "1000"
                         (emacs-redisplay-mode-line-test--line-number-text
                          spans-1000)))
          (should (equal "999"
                         (emacs-redisplay-mode-line-test--line-number-text
                          spans-999)))
          (should (equal (emacs-redisplay--line-spans-mode-text fresh-999) (emacs-redisplay--line-spans-mode-text spans-999)))
          (should (equal (mapconcat #'car (car fresh-999) "")
                         (mapconcat #'car (car spans-999) ""))))))))

(ert-deftest emacs-redisplay-mode-line-test/s22-single-digit-percent ()
  (with-temp-buffer
    (insert (make-string 100 ?x))
    (let ((emacs-window--root nil) (emacs-window--selected nil)
          (emacs-window--id-counter 0))
      (let* ((win (emacs-window-selected-window))
             (emacs-redisplay--mode-line-window win)
             (emacs-redisplay--mode-line-end 50))
        (setf (emacs-window-buffer win) (current-buffer))
        (emacs-window-set-window-start win 2)
        (should (equal (emacs-redisplay--mode-line-format-to-string "%p" (current-buffer)) " 1%"))))))

(ert-deftest emacs-redisplay-mode-line-test/s22-simple-format-keeps-face ()
  (with-temp-buffer
    (setq-local mode-line-format " %b ")
    (let ((emacs-window--root nil) (emacs-window--selected nil)
          (emacs-window--id-counter 0))
      (let ((win (emacs-window-selected-window)))
        (setf (emacs-window-buffer win) (current-buffer))
        (let ((spans (emacs-redisplay-mode-line-spans win 80 (point-max))))
          (should (equal (mapconcat #'car spans "")
                         (concat " " (buffer-name) " ")))
          (should (equal (cdar spans) (emacs-redisplay-realize-face 'mode-line))))))))

(ert-deftest emacs-redisplay-mode-line-test/paint-runs-preserve-face-boundaries ()
  (with-temp-buffer
    (setq-local mode-line-format
                '("ab" "cd" (:propertize "EF" face bold) "gh"))
    (let ((emacs-window--root nil) (emacs-window--selected nil)
          (emacs-window--id-counter 0))
      (let ((win (emacs-window-selected-window)))
        (setf (emacs-window-buffer win) (current-buffer))
        (cl-letf (((symbol-function 'emacs-redisplay-realize-face) #'identity))
          (let ((spans (emacs-redisplay-mode-line-spans win 80 (point-max))))
            (should (equal (mapcar #'car spans) '("abcd" "EF" "gh")))
            (should (equal (cdar spans) (cdr (nth 2 spans))))
            (should-not (equal (cdar spans) (cdr (nth 1 spans))))))))))

(defun emacs-redisplay-mode-line-test--public-string (format buffer optimize)
  "Format FORMAT for BUFFER with public properties and OPTIMIZE setting."
  (let ((emacs-redisplay--ml-public t)
        (emacs-redisplay--ml-optimize-spans optimize)
        (emacs-redisplay--ml-element-number 0)
        (emacs-redisplay--ml-call-depth 0)
        (emacs-redisplay--ml-risky nil))
    (mapconcat #'car (emacs-redisplay--ml-spans format buffer nil 80 0) "")))

(ert-deftest emacs-redisplay-mode-line-test/optimized-output-matches-reference-properties ()
  "Fast walker output matches the reference path, including text properties."
  (let ((buffer (generate-new-buffer " *ml-properties*")))
    (unwind-protect
        (with-current-buffer buffer
          (insert "ab\ncd")
          (goto-char (point-max))
          (let* ((window (emacs-window-selected-window))
                 (emacs-redisplay--mode-line-window window)
                 (emacs-redisplay--mode-line-end (point-max))
                 (emacs-redisplay--ml-point-override (point-max))
                 (map (make-sparse-keymap))
                 (risky (make-symbol "ml-risky-test"))
                 (formats (list 'mode-line-modes 'mode-line-position
                                '("before" "" "after")
                                (list '(:eval (propertize "eval" 'help-echo "tip"
                                                         'mouse-face 'highlight))
                                      "after-eval")
                                "L%l C%c"
                                risky
                                (list :propertize
                                      '("ab" (:eval (propertize "cd" 'face 'bold)))
                                      'face 'mode-line-highlight
                                      'help-echo "nested"
                                      'local-map map
                                      'mouse-face 'highlight))))
            (let (mismatches)
            (setf (emacs-window-buffer window) buffer)
            (emacs-window-set-window-point window (point))
            (set risky '(:eval (progn (error "risky mode-line value ran") "bad")))
            (dolist (format formats)
              (let ((fast (emacs-redisplay-mode-line-test--public-string
                           format buffer t))
                    (reference (emacs-redisplay-mode-line-test--public-string
                                format buffer nil)))
                (unless (equal-including-properties fast reference)
                  (let ((position 0))
                    (while (and (< position (min (length fast) (length reference)))
                                (equal-including-properties
                                 (substring fast position (1+ position))
                                 (substring reference position (1+ position))))
                      (setq position (1+ position)))
                    (push (list format position
                                (and (< position (length fast))
                                     (text-properties-at position fast))
                                (and (< position (length reference))
                                     (text-properties-at position reference)))
                          mismatches))))
              (should-not mismatches)))))
      (kill-buffer buffer))))

(ert-deftest emacs-redisplay-mode-line-test/simple-symbol-value-is-looked-up-once ()
  "The public walker reuses a symbol's value for expansion and tagging."
  (let ((buffer (generate-new-buffer " *ml-symbol-value*"))
        (symbol (make-symbol "ml-symbol-value"))
        (calls 0)
        (original (symbol-function 'emacs-redisplay--ml-local)))
    (unwind-protect
        (with-current-buffer buffer
          (set symbol "value")
          (cl-letf (((symbol-function 'emacs-redisplay--ml-local)
                     (lambda (name target default)
                       (when (eq name symbol) (setq calls (1+ calls)))
                       (funcall original name target default))))
            (emacs-redisplay-mode-line-test--public-string symbol buffer t))
          (should (= calls 1)))
      (kill-buffer buffer))))

(ert-deftest emacs-redisplay-mode-line-test/simple-public-leaf-skips-recursive-walker ()
  "A plain public string leaf keeps its properties without recursive dispatch."
  (let ((buffer (generate-new-buffer " *ml-public-leaf*"))
        (calls 0)
        (original (symbol-function 'emacs-redisplay--ml-spans-walk)))
    (unwind-protect
        (with-current-buffer buffer
          (cl-letf (((symbol-function 'emacs-redisplay--ml-spans-walk)
                     (lambda (&rest arguments)
                       (setq calls (1+ calls))
                       (apply original arguments))))
            (let ((text
                   (emacs-redisplay-mode-line-test--public-string
                    (propertize "leaf" 'help-echo "source") buffer t)))
              (should (equal (substring-no-properties text) "leaf"))
              (should (= calls 0))
              (should (= (get-text-property 0 'mode-line-elt-no text) 1))
              (should (equal (get-text-property 0 'help-echo text) "source")))))
      (kill-buffer buffer))))

(ert-deftest emacs-redisplay-mode-line-test/literal-leaf-does-not-increment-call-depth ()
  "A string leaf does not need a dynamic recursion-depth binding."
  (let ((buffer (generate-new-buffer " *ml-leaf-depth*"))
        (depth nil)
        (original (symbol-function 'emacs-redisplay--ml-escape)))
    (unwind-protect
        (with-current-buffer buffer
          (let ((emacs-redisplay--ml-call-depth 0))
            (cl-letf (((symbol-function 'emacs-redisplay--ml-escape)
                       (lambda (&rest arguments)
                         (setq depth emacs-redisplay--ml-call-depth)
                         (apply original arguments))))
              (emacs-redisplay-mode-line-test--public-string "%b" buffer t)))
          (should (equal depth 0)))
      (kill-buffer buffer))))

(ert-deftest emacs-redisplay-mode-line-test/constant-cache-hit-does-not-copy-source-strings ()
  "A constant-cache hit compares source strings without cloning them."
  (let* ((format (list "plain"))
         (strings (list "plain"))
         (emacs-redisplay--ml-constant-cache (make-hash-table :test #'eq))
         (calls 0)
         (original (symbol-function 'substring-no-properties)))
    (emacs-redisplay--ml-cache-constant-strings format strings)
    (cl-letf (((symbol-function 'substring-no-properties)
               (lambda (&rest arguments)
                 (setq calls (1+ calls))
                 (apply original arguments))))
      (emacs-redisplay--ml-cache-constant-strings format strings))
    (should (= calls 0))))

(ert-deftest emacs-redisplay-mode-line-test/plain-propertize-skips-empty-face-removal ()
  "A plain :propertize leaf does not scan to remove a face it has none of."
  (let ((buffer (generate-new-buffer " *ml-plain-propertize*"))
        (face-removals 0)
        (property-additions 0)
        (property-sets 0)
        (original-remove (symbol-function 'remove-text-properties))
        (original-add (symbol-function 'add-text-properties))
        (original-set (symbol-function 'set-text-properties)))
    (unwind-protect
        (with-current-buffer buffer
          (let ((fast
                 (cl-letf (((symbol-function 'remove-text-properties)
                            (lambda (&rest arguments)
                              (when (equal (nth 2 arguments) '(face nil))
                                (setq face-removals (1+ face-removals)))
                              (apply original-remove arguments)))
                           ((symbol-function 'add-text-properties)
                            (lambda (&rest arguments)
                              (setq property-additions (1+ property-additions))
                              (apply original-add arguments)))
                           ((symbol-function 'set-text-properties)
                            (lambda (&rest arguments)
                              (setq property-sets (1+ property-sets))
                              (apply original-set arguments))))
                   (emacs-redisplay-mode-line-test--public-string
                    '(:propertize "position" help-echo "tip") buffer t)))
                (reference
                 (emacs-redisplay-mode-line-test--public-string
                  '(:propertize "position" help-echo "tip") buffer nil)))
            (should (equal-including-properties fast reference))
            (should (= face-removals 0))
            (should (= property-additions 1))
            (should (= property-sets 1))))
      (kill-buffer buffer))))

(ert-deftest emacs-redisplay-mode-line-test/public-compound-skips-unused-call-depth ()
  "Public formatting with properties enabled does not bind unused depth."
  (let ((buffer (generate-new-buffer " *ml-public-call-depth*"))
        (depth nil)
        (walker-arguments nil)
        (original (symbol-function 'emacs-redisplay--ml-spans-walk)))
    (unwind-protect
        (with-current-buffer buffer
          (let ((fast
                 (cl-letf (((symbol-function 'emacs-redisplay--ml-spans-walk)
                            (lambda (&rest arguments)
                              (unless walker-arguments
                                (setq depth emacs-redisplay--ml-call-depth
                                      walker-arguments (length arguments)))
                              (apply original arguments))))
                   (emacs-redisplay-mode-line-test--public-string
                    '(:propertize "x" face bold) buffer t)))
                (reference
                 (emacs-redisplay-mode-line-test--public-string
                  '(:propertize "x" face bold) buffer nil)))
            (should (equal-including-properties fast reference))
            (should (= depth 0))
            (should (= walker-arguments 6))))
      (kill-buffer buffer))))

(ert-deftest emacs-redisplay-mode-line-test/position-format-identity-is-detected ()
  "Recognize the exact mode-line-position tree for its reference path."
  (let ((buffer (generate-new-buffer " *ml-position-format*"))
        (format '((:propertize " L%l" help-echo "Position"))))
    (unwind-protect
        (with-current-buffer buffer
          (set (make-local-variable 'mode-line-position) format)
          (should (emacs-redisplay--ml-position-format-p format buffer))
          (should-not
           (emacs-redisplay--ml-position-format-p (copy-tree format) buffer)))
      (kill-buffer buffer))))

(provide 'emacs-redisplay-mode-line-test)
;;; emacs-redisplay-mode-line-test.el ends here
