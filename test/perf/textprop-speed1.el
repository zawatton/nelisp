;;; textprop-speed1.el --- synthetic Org property timings -*- lexical-binding: t; -*-

(require 'org)

(defvar textprop-speed1-only (getenv "TEXTPROP_BENCH_ONLY")
  "When set, time only the benchmark with this name.")

(defvar textprop-speed1-normal (getenv "TEXTPROP_BENCH_NORMAL")
  "When set, time primitives with undo enabled and modification hooks active.")

(defun textprop-speed1-modification-hook (&rest _bounds)
  "An empty modification hook for measuring dispatch.")

(defun textprop-speed1-properties (properties)
  "Keep the benchmark hook installed when replacing PROPERTIES."
  (if textprop-speed1-normal
      (append properties '(modification-hooks (textprop-speed1-modification-hook)))
    properties))

(defun textprop-speed1-time (name count prepare operation)
  (when (or (null textprop-speed1-only) (equal name textprop-speed1-only))
    (let* ((elapsed 0.0)
           (primitive (not (string-prefix-p "org-" name)))
           (normal (and primitive textprop-speed1-normal))
           (silent (and primitive (not normal)))
           (before-change-functions (unless normal before-change-functions))
           (after-change-functions (if normal '(textprop-speed1-modification-hook)
                                     after-change-functions))
           (inhibit-read-only (or silent inhibit-read-only))
           (inhibit-modification-hooks silent))
      (dotimes (i count)
        (when normal (setq buffer-undo-list nil))
        (when prepare (funcall prepare i))
        (let ((begin (float-time)))
          (funcall operation i)
          (setq elapsed (+ elapsed (- (float-time) begin)))))
      (princ (format "%s %.3f us/call (%d calls)\n"
                     name (/ (* 1000000 elapsed) count) count)))))

(defun textprop-speed1-fill ()
  (let* ((line "* Heading with 日本語\nSome body text and a link.\n")
         (inhibit-modification-hooks t)
         (state 411)
         (i 0))
    (insert (apply #'concat (make-list (/ 500000 (length line)) line))
            (substring line 0 (% 500000 (length line))))
    (goto-char (point-min))
    (while (< (point) (point-max))
      (setq state (logand 65535 (+ (* state 25173) 13849)))
      (let ((end (min (point-max) (+ (point) 25 (% (ash state -4) 51)))))
        (add-text-properties
         (point) end
         (aref [(face bold fontified t)
                (face italic invisible textprop-speed1)
                (fontified t textprop-speed1-fold folded)
                (invisible textprop-speed1 face underline)]
               (% i 4)))
        (setq i (1+ i))
        (goto-char end)))))

(with-temp-buffer
  (org-mode)
  (buffer-disable-undo)
  (textprop-speed1-fill)
  (when textprop-speed1-normal
    (let ((inhibit-read-only t) (inhibit-modification-hooks t))
      (put-text-property (point-min) (point-max) 'modification-hooks
                         '(textprop-speed1-modification-hook)))
    (buffer-enable-undo))
  (let ((start 101) (full (point-max)) (string (copy-sequence "some 日本語 text")))
    (dolist (width '(1 80 all))
      (let* ((lo (if (eq width 'all) (point-min) start))
             (hi (if (eq width 'all) full (+ start width)))
             (n (if (eq width 'all) 10 5000)))
        (textprop-speed1-time
         (format "put-%s" width) n nil
         (lambda (i) (put-text-property lo hi 'benchmark (% i 2))))
        (textprop-speed1-time
         (format "add-%s" width) n nil
         (lambda (i) (add-text-properties lo hi (list 'benchmark (% i 2)))))
        (textprop-speed1-time
         (format "remove-%s" width) n
         (lambda (_) (put-text-property lo hi 'benchmark-removed t))
         (lambda (_) (remove-text-properties lo hi '(benchmark-removed nil))))
        (unless (eq width 'all)
          (let ((even (textprop-speed1-properties '(benchmark 0)))
                (odd (textprop-speed1-properties '(benchmark 1))))
            (textprop-speed1-time
             (format "set-%s" width) n nil
             (lambda (i) (set-text-properties lo hi (if (zerop (% i 2)) even odd))))))))
    (textprop-speed1-time
     "remove-list-all" 10
     (lambda (_) (put-text-property (point-min) full 'benchmark-removed t))
     (lambda (_) (remove-list-of-text-properties (point-min) full '(benchmark-removed))))
    (textprop-speed1-time
     "fontified-nil" 10 (lambda (_) (put-text-property (point-min) full 'fontified t))
     (lambda (_) (put-text-property (point-min) full 'fontified nil)))
    (textprop-speed1-time
     "fontified-nil-unchanged" 10 (lambda (_) (put-text-property (point-min) full 'fontified nil))
     (lambda (_) (put-text-property (point-min) full 'fontified nil)))
    (when (or (null textprop-speed1-only) (equal textprop-speed1-only "set-all"))
      (let ((corpus (buffer-substring (point-min) full))
            (properties (textprop-speed1-properties '(benchmark t)))
            (inhibit-modification-hooks t))
        (textprop-speed1-time
         "set-all" 10
         (lambda (_) (erase-buffer) (insert corpus))
         (lambda (_) (set-text-properties (point-min) (point-max) properties)))
        (erase-buffer)
        (insert corpus)))
    (dolist (function '(next-single-property-change next-single-char-property-change
                        previous-single-char-property-change))
      (textprop-speed1-time (symbol-name function) 5000 nil
                            (lambda (_) (funcall function start 'face))))
    (let ((overlay (make-overlay (+ start 2) (+ start 9))))
      (overlay-put overlay 'priority 1)
      (overlay-put overlay 'face 'italic)
      (textprop-speed1-time "next-single-char-property-change-overlay" 5000 nil
                            (lambda (_) (next-single-char-property-change start 'face)))
      (textprop-speed1-time "previous-single-char-property-change-overlay" 5000 nil
                            (lambda (_) (previous-single-char-property-change
                                         (+ start 12) 'face)))
      (delete-overlay overlay))
    (textprop-speed1-time "next-property-change" 5000 nil
                          (lambda (_) (next-property-change start)))
    (textprop-speed1-time "text-property-any" 5000 nil
                          (lambda (_) (text-property-any start (+ start 80) 'face 'bold)))
    (textprop-speed1-time "text-property-not-all" 5000 nil
                          (lambda (_) (text-property-not-all start (+ start 80) 'face 'bold)))
    (let ((edit-pos (1+ start)))
      (textprop-speed1-time "insert" 5000
                            (lambda (i)
                              (unless (zerop i) (delete-region edit-pos (1+ edit-pos)))
                              (goto-char edit-pos))
                            (lambda (_) (insert-and-inherit "雪")))
      (textprop-speed1-time "delete" 5000
                            (lambda (_) (goto-char edit-pos) (insert-and-inherit "雪"))
                            (lambda (_) (delete-region edit-pos (1+ edit-pos)))))
    (textprop-speed1-time "propertize" 5000 nil
                          (lambda (_) (propertize "text 雪" 'face 'bold)))
    (textprop-speed1-time "put-string" 5000 nil
                          (lambda (i) (put-text-property 1 5 'face (% i 2) string)))
    (textprop-speed1-time "org-fold-core-region" 500
                          (lambda (_) (org-fold-core-region 20 90 nil 'outline))
                          (lambda (_) (org-fold-core-region 20 90 t 'outline)))
    (textprop-speed1-time "org-cycle" 100 (lambda (_) (goto-char (point-min)))
                          (lambda (_) (org-cycle)))))
