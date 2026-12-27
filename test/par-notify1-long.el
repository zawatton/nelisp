;; -*- lexical-binding: t -*-
;; A long session of file notification: 2000 file changes under
;; auto-revert, a Dired buffer that follows its directory, 200 watches and
;; a watched directory that is deleted and made again.  Prints counts that
;; do not depend on the machine.  N_CHANGES in the environment shortens it.
(require 'cl-lib)
(require 'filenotify)
(require 'autorevert)
(require 'dired)

(defvar l-root (file-name-as-directory (make-temp-file "long" t)))
(setq default-directory l-root inhibit-message t create-lockfiles nil
      auto-save-default nil make-backup-files nil message-log-max nil
      auto-revert-verbose nil auto-revert-interval 0.05)
;; The lockout only postpones a second revert of one buffer; 2.5 seconds
;; per change would make the session hours long.
(setq auto-revert--lockout-interval 0.001)

(defun l-say (label value) (princ (format "%s: %S\n" label value)))

(defun l-wait (predicate)
  "Handle events until PREDICATE is non-nil; return its value within 10 s."
  (let ((end (+ (float-time) 10)) done)
    (while (not (or (setq done (funcall predicate)) (> (float-time) end)))
      (read-event nil nil 0.005))
    done))

(defun l-settle ()
  (dotimes (_ 20) (read-event nil nil 0.005)))

(defun l-descriptors ()
  (length (directory-files "/proc/self/fd")))

(defun l-resident-kb ()
  "Resident size after a collection, so that samples are comparable."
  (garbage-collect)
  (with-temp-buffer
    (insert-file-contents "/proc/self/status")
    (re-search-forward "^VmRSS:[ \t]+\\([0-9]+\\)")
    (string-to-number (match-string 1))))

(defvar l-changes
  (let ((n (getenv "N_CHANGES"))) (if n (string-to-number n) 2000)))
(defvar l-files (cl-loop for i below 10 collect (format "f%d" i)))
(dolist (f l-files) (write-region "0\n" nil f nil 'silent))
(defvar l-buffers (mapcar #'find-file-noselect l-files))

(defun l-text (buffer)
  (with-current-buffer buffer (buffer-substring-no-properties (point-min) (point-max))))

(defun l-run (first count)
  "Make COUNT changes numbered from FIRST; return how many never showed."
  (let ((lost 0))
    (dotimes (k count)
      (let* ((serial (+ first k))
             (i (% serial 10))
             (text (format "change %d\n" serial))
             (buffer (nth i l-buffers)))
        ;; Alternate writing in place with renaming over the file, as
        ;; editors do.
        (if (= 0 (% (/ serial 10) 2))
            (write-region text nil (nth i l-files) nil 'silent)
          (write-region text nil "incoming" nil 'silent)
          (rename-file "incoming" (nth i l-files) t))
        (unless (l-wait (lambda () (equal (l-text buffer) text)))
          (setq lost (1+ lost)))))
    lost))

(defvar l-before (l-descriptors))

;; auto-revert-mode in each buffer
(dolist (b l-buffers) (with-current-buffer b (auto-revert-mode 1)))
(l-say "auto-revert-mode watching"
       (cl-every (lambda (b) (buffer-local-value 'auto-revert-notify-watch-descriptor b))
                 l-buffers))
(defvar l-warm (/ l-changes 8))
(l-say "warm-up lost" (l-run 0 l-warm))
(defvar l-memory (l-resident-kb))
(l-say "auto-revert-mode lost" (l-run l-warm (- (/ l-changes 2) l-warm)))
(dolist (b l-buffers) (with-current-buffer b (auto-revert-mode -1)))
(l-settle)
(l-say "descriptors left after auto-revert-mode" (hash-table-count file-notify-descriptors))

;; global-auto-revert-mode
(global-auto-revert-mode 1)
(l-settle)
(l-say "global-auto-revert-mode lost" (l-run (/ l-changes 2) (/ l-changes 2)))
(global-auto-revert-mode -1)
(l-settle)
(l-say "descriptors left after global-auto-revert-mode"
       (hash-table-count file-notify-descriptors))

;; Dired follows creations, renames and deletions
(make-directory "d")
(defvar l-dired (dired-noselect (expand-file-name "d")))
(with-current-buffer l-dired (auto-revert-mode 1))
(defun l-listed (name)
  (with-current-buffer l-dired
    (save-excursion
      (goto-char (point-min))
      (re-search-forward (concat " " (regexp-quote name) "$") nil t))))
(defvar l-missed 0)
(dotimes (k 20)
  (let ((a (format "d/new%d" k)) (b (format "moved%d" k)))
    (write-region "x" nil a nil 'silent)
    (unless (l-wait (lambda () (l-listed (file-name-nondirectory a)))) (cl-incf l-missed))
    (rename-file a (concat "d/" b))
    (unless (l-wait (lambda () (l-listed b))) (cl-incf l-missed))
    (delete-file (concat "d/" b))
    (unless (l-wait (lambda () (not (l-listed b)))) (cl-incf l-missed))))
(l-say "dired missed" l-missed)
(kill-buffer l-dired)
(l-settle)
(l-say "descriptors left after dired" (hash-table-count file-notify-descriptors))

;; 200 watches added and removed.  Each watched file has its own directory:
;; GNU 31.1 itself reports only some of the changes when 200 watches are on
;; files of one directory.
(make-directory "w")
(defvar l-events nil)
(defvar l-watched
  (cl-loop for i below 200
           collect (let ((f (format "w/%d/f" i)))
                     (make-directory (format "w/%d" i))
                     (write-region "" nil f nil 'silent)
                     (file-notify-add-watch (expand-file-name f) '(change)
                                            (lambda (e) (push (nth 1 e) l-events))))))
(l-say "watches" (list (length (delete-dups (copy-sequence l-watched)))
                       (cl-count-if #'file-notify-valid-p l-watched)))
(l-settle)
(setq l-events nil)
(dotimes (i 200) (write-region "y" nil (format "w/%d/f" i) nil 'silent))
(l-say "each of 200 reported"
       (l-wait (lambda () (>= (cl-count 'changed l-events) 200))))
(mapc #'file-notify-rm-watch l-watched)
(l-settle)
(l-say "after removal" (list (cl-count-if #'file-notify-valid-p l-watched)
                             (hash-table-count file-notify-descriptors)))

;; a watched directory is deleted and made again, ten times
(defvar l-cycles-ok 0)
(dotimes (_ 10)
  (make-directory "gone" t)
  (let* ((seen nil)
         (watch (file-notify-add-watch (expand-file-name "gone") '(change)
                                       (lambda (e) (push (nth 1 e) seen)))))
    (write-region "1" nil "gone/a" nil 'silent)
    (let ((created (l-wait (lambda () (memq 'created seen)))))
      (delete-directory "gone" t)
      (let ((stopped (l-wait (lambda () (memq 'stopped seen)))))
        (when (and created stopped (not (file-notify-valid-p watch)))
          (cl-incf l-cycles-ok))))))
(l-say "delete and remake cycles" l-cycles-ok)
(l-say "descriptors left after cycles" (hash-table-count file-notify-descriptors))

(dolist (b l-buffers) (kill-buffer b))
(l-settle)
;; One inotify descriptor may stay open for the session.
(l-say "file descriptors level" (<= (- (l-descriptors) l-before) 1))
(l-say "memory level" (< (- (l-resident-kb) l-memory) (* 200 1024)))
(delete-directory l-root t)
