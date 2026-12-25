;;; emacs-dired-listing.el --- Batch properties for GNU ls listings -*- lexical-binding: t; -*-

(defvar first-change-hook nil)

;; GNU's general paths remain in files.el and dired.el.  These helpers build
;; interval trees off-buffer before publishing them in a quiet native buffer.

(defconst emacs-dired-listing--file-functions
  (mapcar (lambda (name) (cons name (symbol-function name)))
          '(buffer-substring-no-properties char-after decode-coding-region
            decode-coding-string equal-including-properties get-text-property
            goto-char next-property-change next-single-property-change
            point point-min point-max put-text-property read text-properties-at)))

(defvar emacs-dired-listing--dired-functions nil)

(defun emacs-dired-listing--unchanged-p (functions)
  (while (and functions
              (eq (cdar functions) (symbol-function (caar functions))))
    (setq functions (cdr functions)))
  (not functions))

(defun emacs-dired-listing--quiet-p ()
  (and (eq buffer-undo-list t)
       (eq inhibit-read-only t)
       (null before-change-functions)
       (null after-change-functions)
       ;; The listing's first text edit runs the hook.  Only batch when
       ;; publishing properties cannot itself be the first change.
       (or (null first-change-hook) inhibit-modification-hooks
           (buffer-modified-p))
       (null combine-after-change-calls)
       (null emacs-buffer-builtins--after-change-buffer)
       (null (nelisp-buffer-overlays nelisp--current-buffer))
       (not (buffer-base-buffer))
       (not (and emacs-buffer-builtins--indirect-made
                 (emacs-buffer-builtins--indirect-family nelisp--current-buffer)))
       (null default-text-properties)
       (null char-property-alias-alist)
       (emacs-dired-listing--unchanged-p emacs-dired-listing--file-functions)))

(defun emacs-dired-listing--commit (root count)
  (when (or (> count 1) (nelisp-buffer-text-properties nelisp--current-buffer))
    (setq emacs-buffer-builtins--interval-insert-behind-hooks nil
          emacs-buffer-builtins--interval-insert-in-front-hooks nil))
  ;; The plans only add listing-owned keys; untouched headers/suffixes
  ;; retain their old fields. A known negative therefore remains valid.
  (setf (nelisp-buffer-text-properties nelisp--current-buffer) root)
  (emacs-buffer--native-property-mutation-committed nelisp--current-buffer t count))

(defun emacs-dired-listing--put-offsets (beg end)
  "Apply the offsets at point..END returned by ls --dired for text at BEG."
  (when (and (fboundp 'nelisp--read-all-from-string-native)
             (emacs-dired-listing--quiet-p)
             (null (nelisp-buffer-text-properties nelisp--current-buffer))
             (<= (- end (point)) 32768))
    (let* ((line (line-beginning-position))
           (raw (buffer-substring-no-properties beg line))
           (text (buffer-substring-no-properties (point) end)))
      (when (and (nelisp--file-name-ascii-p raw)
                 (string-match-p "\\`[ 0-9]+\\'" text))
        (let ((offsets (ignore-errors
                         (car (nelisp--read-all-from-string-native
                               (concat "(" text ")")))))
              (raw (string-as-unibyte raw))
              (previous 1) (count 0) nodes)
          (when offsets
            (catch 'unsupported
              (while offsets
                (let ((start (+ beg (pop offsets)))
                      (finish (pop offsets)))
                  (unless (integerp finish) (throw 'unsupported nil))
                  (setq finish (+ beg finish))
                  (unless (and (<= previous start) (< start finish) (< finish line)
                               (memq (aref raw (- finish beg))
                                     '(?\n ?\s ?/ ?* ?@ ?% ?= ?|)))
                    (throw 'unsupported nil))
                  (when (< previous start)
                    (push (vector nil nil (- start previous) nil 0 0) nodes))
                  (push (vector nil nil (- finish start) (list 'dired-filename t) 0 0)
                        nodes)
                  (setq previous finish count (1+ count))))
              (push (vector nil nil (- (1+ (buffer-size)) previous) nil 0 0) nodes)
              (emacs-dired-listing--commit (nelisp--tp-build (nreverse nodes)) count)
              t)))))))

(defun emacs-dired-listing--decode-plan (beg end coding coding-no-eol)
  "Return raw text when CODING's decoding can leave properties untouched."
  (when (and (eq coding 'utf-8-unix) (eq coding coding-no-eol)
             (emacs-dired-listing--quiet-p))
    (let ((root (nelisp-buffer-text-properties nelisp--current-buffer))
          (lo (1- beg)) (hi (1- end))
          (raw (buffer-substring-no-properties beg end)))
      (when (nelisp--file-name-ascii-p raw)
        (catch 'unsupported
          (nelisp--tp-do-span (node offset root lo hi stop)
            (let ((props (aref node 3)))
              (unless (or (null props) (equal props '(dired-filename t)))
                (throw 'unsupported nil))))
          (list raw))))))

(defun emacs-dired-listing--identity-decode-p (plan)
  (equal-including-properties
   (decode-coding-string (car plan) 'utf-8-unix) (car plan)))

(defun emacs-dired-listing--annotation-plan (beg end)
  "Return the start, edit count and intervals for ordinary ls filename lines."
  (let* ((root (nelisp-buffer-text-properties nelisp--current-buffer))
         (lo (1- beg)) (hi (1- end))
         (text (buffer-substring-no-properties beg end))
         (raw (and (nelisp--file-name-ascii-p text) (string-as-unibyte text)))
         (newline (unibyte-string 10))
         first cursor covered (count 0) nodes)
    (when (and root raw)
      (catch 'unsupported
        (nelisp--tp-do-span (node offset root lo hi stop)
          (let ((props (aref node 3)))
            (when props
              (cond
               ((equal props '(dired-filename t))
                (let* ((start (- offset lo))
                       (finish (+ start (aref node 2))))
                  (unless first
                    (when (< start 0) (throw 'unsupported nil))
                    (setq cursor 0)
                    (let ((nl (string-search newline raw)))
                      (while (and nl (< nl start))
                        (setq cursor (1+ nl)
                              nl (string-search newline raw cursor))))
                    (setq first cursor covered cursor))
                  ;; Each filename must be the last field on this physical
                  ;; line.  Leave symlinks, suffixes and multiline names to
                  ;; the general path.
                  (unless (and (> (- start cursor) 2) (< finish (length raw))
                               (eq (aref raw cursor) ?\s)
                               (eq (aref raw (1- start)) ?\s)
                               (eql (string-search newline raw cursor) finish))
                    (throw 'unsupported nil))
                  (push (vector nil nil (- (1+ cursor) covered) nil 0 0) nodes)
                  (push (vector nil nil (- start cursor 2)
                                (list 'invisible 'dired-hide-details-detail) 0 0)
                        nodes)
                  (push (vector nil nil 1 nil 0 0) nodes)
                  ;; GNU's add-text-properties adds the new keys to the
                  ;; front of each filename's existing plist.
                  (push (vector nil nil (- finish start)
                                (list 'help-echo "mouse-2: visit this file in other window"
                                      'mouse-face 'highlight 'dired-filename t)
                                0 0)
                        nodes)
                  (setq covered finish cursor (1+ finish) count (+ count 2))))
               (first (throw 'unsupported nil))))))
        (when (and first (= cursor (length raw)))
          (push (vector nil nil 1 nil 0 0) nodes)
          (list (+ beg first) count (nreverse nodes)))))))

(defun emacs-dired-listing--annotate (original beg end)
  (let ((plan (and (emacs-dired-listing--quiet-p)
                   (emacs-dired-listing--unchanged-p emacs-dired-listing--dired-functions)
                   (not dired-hide-details-preserved-columns)
                   (not dired-filename-display-length)
                   (not (bound-and-true-p dired-click-to-select-mode))
                   (not (and dired-mouse-drag-files (fboundp 'x-begin-drag)))
                   (emacs-dired-listing--annotation-plan beg end))))
    (if (not plan)
        (funcall original beg end)
      (let ((start (car plan)))
        ;; Headers and the disk-space line still use the GNU annotator.
        (when (< beg start) (funcall original beg start))
        (let* ((root (nelisp-buffer-text-properties nelisp--current-buffer))
               (middle (nelisp--tp-build (nth 2 plan)))
               (split (nelisp--tp-split root (1- start)))
               (suffix (cdr (nelisp--tp-split (cdr split) (- end start)))))
          (emacs-dired-listing--commit
           (nelisp--tp-join (nelisp--tp-join (car split) middle) suffix)
           (cadr plan)))))))

(with-eval-after-load 'dired
  (when (fboundp 'nelisp--tp-set-intervals)
    (setq emacs-dired-listing--dired-functions
          (mapcar (lambda (name) (cons name (symbol-function name)))
                  '(add-text-properties dired--get-ellipsis-length
                    dired-move-to-end-of-filename dired-move-to-filename
                    forward-line line-beginning-position line-end-position
                    pos-bol re-search-forward remove-overlays)))
    (advice-add 'dired-insert-set-properties :around #'emacs-dired-listing--annotate)))

(provide 'emacs-dired-listing)
;;; emacs-dired-listing.el ends here
