;;; tall-rows.el --- Partial against full layout with rows of different heights -*- lexical-binding: t; -*-

;; Random edits in buffers whose lines have faces of several heights.  Every
;; third step the rows on display are compared with those of a full layout.
;; The file named by WL_OUT gets one line per difference and a summary.

;;; Code:

(defvar tall-rows-differ 0)
(defvar tall-rows-checked 0)
(defvar tall-rows-partial 0)
(defvar tall-rows-steps 0)
(defun tall-rows-say (format &rest arguments)
  (write-region (concat (apply #'format format arguments) "\n") nil (getenv "WL_OUT") t 'silent))
(defun tall-rows-matrix ()
  (emacs-redisplay-glyph-matrix nelisp-gui-frontend--redisplay (selected-window)))
(defun tall-rows-dump ()
  "What is on display: start, end, height and text of each row, and the offsets."
  (let ((matrix (tall-rows-matrix)))
    (list (window-start) (point)
          (append (emacs-redisplay-glyph-matrix-pixel-row-offsets matrix) nil)
          (emacs-redisplay-glyph-matrix-cursor matrix)
          (mapcar (lambda (row)
                    (list (emacs-redisplay-glyph-row-start-pos row)
                          (emacs-redisplay-glyph-row-end-pos row)
                          (or (emacs-redisplay-glyph-row-pixel-height row) (frame-char-height))
                          (emacs-redisplay-glyph-row-used row)
                          (emacs-redisplay-glyph-row-hash row)))
                  ;; The mode line shows the position and is left out.
                  (butlast (append (emacs-redisplay-glyph-matrix-rows matrix) nil))))))
;; Count the layouts that rebuilt only the edited rows.
(let ((rebuild (symbol-function 'emacs-redisplay--incremental-window-rebuild)))
  (fset 'emacs-redisplay--incremental-window-rebuild
        (lambda (&rest arguments)
          (let ((result (apply rebuild arguments)))
            (when result (setq tall-rows-partial (1+ tall-rows-partial)))
            result))))
(defun tall-rows-full ()
  (let ((matrix (tall-rows-matrix)))
    (setf (emacs-redisplay-glyph-matrix-fingerprint matrix) nil)
    (when (vectorp (emacs-redisplay-glyph-matrix-line-cache matrix))
      (fillarray (emacs-redisplay-glyph-matrix-line-cache matrix) nil)))
  (redisplay t))
(defun tall-rows-run (label faces)
  (switch-to-buffer (generate-new-buffer label))
  (dotimes (i 120)
    (let ((face (nth (% i (length faces)) faces)) (text (format "%d some words of line text 日本\n" i)))
      (insert (if face (propertize text 'face face) text))))
  (goto-char (point-min)) (forward-line 20) (redisplay t)
  (let ((operations '(insert insert insert delete newline join word face up down)))
    (dotimes (step 90)
      (let ((op (nth (random (length operations)) operations)))
        (pcase op
          ('insert (insert "x"))
          ('delete (unless (eobp) (delete-char 1)))
          ('newline (insert "\n"))
          ('join (end-of-line) (unless (eobp) (delete-char 1)))
          ('word (insert (make-string (1+ (random 60)) ?w)))
          ('face (put-text-property (line-beginning-position) (line-end-position) 'face (nth (random (length faces)) faces)))
          ('up (forward-line (- (random 6))))
          ('down (forward-line (random 6))))
        (redisplay t)
        (setq tall-rows-steps (1+ tall-rows-steps))
        (when (= 0 (% step 3))
          (let ((partial (tall-rows-dump)) full)
            (tall-rows-full) (setq full (tall-rows-dump) tall-rows-checked (1+ tall-rows-checked))
            (unless (equal partial full)
              (setq tall-rows-differ (1+ tall-rows-differ))
              (when (< tall-rows-differ 6)
                (tall-rows-say "DIFFERS %s step %d %S: start %S %S offsets %S cursor %S %S rows %S" label step op (car partial) (car full)
                               (equal (nth 2 partial) (nth 2 full)) (nth 3 partial) (nth 3 full)
                               (let ((i 0) bad) (while (nth i (nth 4 full)) (unless (equal (nth i (nth 4 partial)) (nth i (nth 4 full))) (push (list i (nth i (nth 4 partial)) (nth i (nth 4 full))) bad)) (setq i (1+ i))) (seq-take (nreverse bad) 2)))))))))))
(run-with-timer 150 nil (lambda () (tall-rows-say "WATCHDOG") (kill-emacs 1)))
(run-with-timer 1 nil
  (lambda ()
    (blink-cursor-mode -1) (menu-bar-mode -1) (random "tall-rows")
    (condition-case err
        (progn (tall-rows-run "one height" '(nil)) (tall-rows-say "one height: %d of %d edits partial" tall-rows-partial tall-rows-steps) (setq tall-rows-partial 0 tall-rows-steps 0)
               (tall-rows-run "headings" '((:height 1.5) nil nil nil nil)) (tall-rows-run "mixed" '(nil (:height 1.3) (:height 2.0) bold nil (:height 0.8)))
               (tall-rows-run "all tall" '((:height 1.4))))
      (error (tall-rows-say "ERROR %S" err)))
    (tall-rows-say "mixed heights: %d of %d edits partial; %d of %d layouts differ from a full one" tall-rows-partial tall-rows-steps tall-rows-differ tall-rows-checked)
    (tall-rows-say "DONE") (kill-emacs 0)))

;;; tall-rows.el ends here
