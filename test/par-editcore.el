;;; par-editcore.el --- random buffer edits -*- lexical-binding: t; -*-
;; A fixed-seed mix of edits in several buffer set-ups.  The state after every
;; step, then after undoing everything, must equal GNU's.  Running with
;; PAR_EDITCORE_NOLEAF=1 disables the native transaction; the output must not
;; change.

(when (and (getenv "PAR_EDITCORE_NOLEAF") (fboundp 'nelisp--gb-edit))
  (fset 'nelisp--gb-edit (lambda (&rest _) nil)))

(setq inhibit-message t)

(defvar par-ec-seed 1)
(defun par-ec-rand (n)
  (setq par-ec-seed (% (+ (* par-ec-seed 1103) 12345) 1048576))
  (% (/ par-ec-seed 16) (max n 1)))

(defun par-ec-pick (list) (nth (par-ec-rand (length list)) list))

(defvar par-ec-log 0)
(defvar par-ec-md nil)
(defun par-ec-hook (&rest _) (setq par-ec-log (1+ par-ec-log)))

(defun par-ec-pos () (+ (point-min) (par-ec-rand (1+ (- (point-max) (point-min))))))

(defvar par-ec-markers nil)

(defun par-ec-undo-list (list)
  ;; Records of temporary markers depend on when the collector runs.
  (if (eq list t) t
    (mapcar (lambda (e)
              (cond ((and (consp e) (eq (car e) t)) 'modtime)
                    ((and (consp e) (stringp (car e)))
                     (list (substring-no-properties (car e)) (cdr e)))
                    ((and (consp e) (markerp (car e)))
                     (list 'marker (marker-position (car e)) (cdr e)))
                    (t e)))
            (let (keep)
              (dolist (e list)
                (unless (and (consp e) (markerp (car e))
                             (not (memq (car e) par-ec-markers)))
                  (push e keep)))
              (nreverse keep)))))

(defun par-ec-state (markers)
  (list (buffer-substring-no-properties (point-min) (point-max))
        (point) (mapcar #'marker-position markers)
        (par-ec-undo-list buffer-undo-list)
        (buffer-modified-p) par-ec-md))

(defun par-ec-step (multibyte)
  (let ((words (if multibyte '("a" "bb" "\u65e5\u672c" "x\ny" "" "\u8a9e ")
                 '("a" "bb" "word " "x\ny" "" "\n"))))
    (pcase (par-ec-rand 14)
      (0 (insert (par-ec-pick words)))
      (1 (goto-char (par-ec-pos)) (insert (par-ec-pick words)))
      (2 (insert (par-ec-pick '(?q ?\n ?\s))))
      (3 (insert-char ?z (par-ec-rand 3)))
      (4 (let ((a (par-ec-pos)) (b (par-ec-pos)))
           (delete-region a (min b (+ a 5)))))
      (5 (delete-char (if (< (point) (point-max)) 1 (if (> (point) (point-min)) -1 0))))
      (6 (goto-char (point-min))
         (when (re-search-forward (par-ec-pick '("a" "b+" "o" "\n" "q")) nil t)
           (replace-match (par-ec-pick '("R" "" "long text" "a")) t t)
           (setq par-ec-md (list (match-beginning 0) (match-end 0)))))
      (7 (goto-char (par-ec-pos)) (kill-line) (goto-char (par-ec-pos)) (yank))
      (8 (undo-boundary))
      (9 (goto-char (par-ec-pos)))
      (10 (let ((a (par-ec-pos)))
            (delete-and-extract-region a (min (point-max) (+ a 3)))))
      (11 (let ((a (par-ec-pos)) (b (par-ec-pos)))
            (delete-region (max a b) (min a b))))
      (12 (when (= (par-ec-rand 3) 0) (set-buffer-modified-p nil)))
      (13 (let ((last-command-event ?k)) (self-insert-command 1))))))

(defun par-ec-run (name seed multibyte setup)
  (setq par-ec-seed seed par-ec-log 0)
  (with-current-buffer (get-buffer-create (format " *ec-%s*" name))
    (set-buffer-multibyte t)
    (buffer-enable-undo)
    (insert (if multibyte "one \u65e5\u672c\u8a9e two\nthree four\nfive\n"
              "one two three\nfour five six\nseven\n"))
    (setq buffer-undo-list nil)
    (let* ((markers (list (copy-marker 3) (copy-marker 3 t) (copy-marker 10)
                          (copy-marker 10 t) (point-min-marker) (point-max-marker)))
           (start (buffer-substring-no-properties (point-min) (point-max))))
      (setq par-ec-markers markers)
      (funcall setup)
      (undo-boundary)
      (dotimes (i 60)
        (let (err)
          (setq par-ec-md nil)
          (condition-case e (par-ec-step multibyte)
            (error (setq err (car e))))
          (when (= (% i 4) 3) (undo-boundary))
          (prin1 (list name i err (par-ec-state markers)))
          (terpri)))
      (unless (eq buffer-undo-list t)
        (let ((inhibit-read-only t) (n 0) (list buffer-undo-list))
          (undo-boundary)
          (condition-case e
              (progn (undo-start)
                     (while (and pending-undo-list (not (eq pending-undo-list t)) (< n 500))
                       (undo-more 1)
                       (setq n (1+ n))))
            (error (prin1 (list name 'undo-error e)) (terpri)))
          (widen)
          (prin1 (list name 'undone
                       (equal start (buffer-substring-no-properties (point-min) (point-max)))
                       (buffer-substring-no-properties (point-min) (point-max))
                       (point) (mapcar #'marker-position markers)))
          (terpri)))
      (prin1 (list name 'hooks par-ec-log))
      (terpri))
    (kill-buffer)))

(dolist (seed '(7 1234))
  (par-ec-run (format "plain-%d" seed) seed nil #'ignore)
  (par-ec-run (format "multibyte-%d" seed) seed t #'ignore)
  (par-ec-run (format "narrow-%d" seed) seed nil
              (lambda () (narrow-to-region 5 (- (point-max) 4))))
  (par-ec-run (format "props-%d" seed) seed t
              (lambda () (put-text-property 3 12 'face 'bold) (setq buffer-undo-list nil)))
  (par-ec-run (format "overlay-%d" seed) seed nil
              (lambda () (overlay-put (make-overlay 3 12) 'face 'bold)))
  (par-ec-run (format "readonly-%d" seed) seed nil
              (lambda () (put-text-property 6 9 'read-only t) (setq buffer-undo-list nil)))
  (par-ec-run (format "bufro-%d" seed) seed nil (lambda () (setq buffer-read-only t)))
  (par-ec-run (format "hooks-%d" seed) seed nil
              (lambda ()
                (add-hook 'before-change-functions #'par-ec-hook nil t)
                (add-hook 'after-change-functions #'par-ec-hook nil t)))
  (par-ec-run (format "after-%d" seed) seed t
              (lambda () (add-hook 'after-change-functions #'par-ec-hook nil t)))
  (par-ec-run (format "noundo-%d" seed) seed nil
              (lambda () (setq buffer-undo-list t))))

;; Typing runs: amalgamation by twenty, a modified and an unmodified start,
;; and a buffer whose text font lock has propertized.
(defun par-ec-type (name setup)
  (with-current-buffer (get-buffer-create (format " *ec-type-%s*" name))
    (buffer-enable-undo)
    (insert "alpha beta\ngamma\n")
    (setq buffer-undo-list nil par-ec-log 0)
    (let ((markers (list (copy-marker 3) (copy-marker 3 t) (point-max-marker))))
      (setq par-ec-markers markers)
      (goto-char 3)
      (funcall setup)
      (undo-boundary)
      (let ((this-command 'self-insert-command))
        (dotimes (i 47)
          (let ((last-command-event (if (= (% i 9) 8) ?\s (+ ?a (% i 26)))))
            (self-insert-command 1))
          (when (memq i '(0 19 20 21 46))
            (prin1 (list name i (par-ec-state markers) par-ec-log))
            (terpri))))
      (undo-boundary)
      (goto-char 1)
      (kill-line)
      (yank)
      (self-insert-command 1 ?!)
      (prin1 (list name 'kill-yank (par-ec-state markers)
                   (substring-no-properties (car kill-ring))))
      (terpri))
    (kill-buffer)))

(par-ec-type "plain" #'ignore)
(par-ec-type "unmodified" (lambda () (set-buffer-modified-p nil)))
(par-ec-type "faces" (lambda () (put-text-property 1 8 'face 'bold)
                       (setq buffer-undo-list nil)))
(par-ec-type "overlay" (lambda () (overlay-put (make-overlay 2 6) 'face 'bold)))
(par-ec-type "post-hook"
             (lambda () (add-hook 'post-self-insert-hook #'par-ec-hook nil t)))
(par-ec-type "change-hook"
             (lambda () (add-hook 'after-change-functions #'par-ec-hook nil t)))
(par-ec-type "noundo" (lambda () (setq buffer-undo-list t)))
