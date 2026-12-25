;;; regexp-speed.el --- GNU/NeLisp regexp speed workloads -*- lexical-binding: t; -*-
;; Load from the repo root. Set REGEXP_SPEED_ROW and REGEXP_SPEED_MODE=check
;; to print the full result; set MODE=time only after comparing the results.
;; Run each time row in three fresh processes and take the minimum.

(defvar regexp-speed-data)
(load (expand-file-name "test/fixtures/regexp-speed-data.el") nil t t)

(defun regexp-speed-once (regexp)
  (let ((result (string-match regexp "a.xyz")))
    (list result (and result (match-data t)))))

(defun regexp-speed-lookups (names modes)
  (mapcar (lambda (name) (assoc-default name modes 'string-match)) names))

(let* ((row (getenv "REGEXP_SPEED_ROW"))
       (case-fold-search t)
       (check (equal (getenv "REGEXP_SPEED_MODE") "check"))
       (words (nth 0 regexp-speed-data))
       (modes (nth 1 regexp-speed-data))
       (handlers (nth 2 regexp-speed-data))
       (legacy-handlers '(("\\`/[^/:]+:" . tramp-file-name-handler)
                          ("\\.gpg\\'" . epa-file-handler)))
       (distinct (delete-dups (mapcar #'car modes)))
       ;; Keep the cold-run width fixed across GNU builds.
       (regexps (butlast distinct (- (length distinct) 371)))
       (names (mapcar (lambda (word) (concat "a." word)) words))
       (path "/tmp/regexp-speed-missing")
       (count 1)
       (units 1)
       action)
  (cond
   ((equal row "match")
    (setq count 50000
          action (if check
                     (lambda () (regexp-speed-once "\\.xyz\\'"))
                   (lambda () (string-match "\\.xyz\\'" "a.xyz")))))
   ((equal row "key-prefix")
    (setq count 50000
          action (if check
                     (lambda () (list (string-match "\\`C-" "C-c") (match-data t)))
                   (lambda () (string-match "\\`C-" "C-c")))))
   ((equal row "kbd")
    (require 'keymap)
    (setq count 1000 action (lambda () (kbd "C-c a b"))))
   ((equal row "keymap-set")
    (require 'keymap)
    (let ((map (make-sparse-keymap)))
      (setq count 1000
            action (lambda ()
                     (keymap-set map "C-c a b" 'ignore)
                     (when check (lookup-key map (kbd "C-c a b")))))))
   ((equal row "lookups-only")
    (setq action (lambda () (regexp-speed-lookups names modes))))
   ((member row '("compile" "cached-distinct"))
    (setq units (length regexps)
          action (if check
                     (lambda () (mapcar #'regexp-speed-once regexps))
                   (lambda ()
                     (dolist (regexp regexps) (string-match regexp "a.xyz")))))
    (when (equal row "cached-distinct")
      (funcall action)
      (setq count 50)))
   ((equal row "opt")
    (require 'regexp-opt)
    (setq count 5 action (lambda () (regexp-opt words))))
   ((equal row "lookups")
    (require 'regexp-opt)
    (setq action (lambda () (list (regexp-speed-lookups names modes)
                                  (regexp-opt words)))))
   ((member row '("expand-nil" "expand-two" "expand-tramp-epa"
                  "exists-nil" "exists-two" "exists-tramp-epa"))
    (let ((file-name-handler-alist
           (cond ((string-suffix-p "-two" row) legacy-handlers)
                 ((string-suffix-p "-tramp-epa" row) handlers)))
          (operation (if (string-prefix-p "expand-" row)
                         'expand-file-name 'file-exists-p)))
      (setq count 2000)
      (setq action (let ((selected file-name-handler-alist))
                     (lambda () (let ((file-name-handler-alist selected))
                                  (if (eq operation 'expand-file-name)
                                      (expand-file-name path "/tmp/regexp-speed-base/")
                                    (file-exists-p path))))))))
   ((equal row "macroexpand-all")
    (require 'macroexp)
    (setq count 5000 action
          (lambda () (macroexpand-all '(when x (unless y (push x z)))))))
   ((member row '("evil" "org"))
    (let ((feature (intern row)))
      (setq action (lambda () (require feature)))))
   (t (error "Unknown regexp benchmark row %S" row)))
  (if check
      (prin1 (funcall action))
    (let ((start (current-time)))
      (dotimes (_ count) (funcall action))
      (prin1 (/ (* 1000000.0 (float-time (time-subtract (current-time) start)))
                (* count units)))))
  (terpri))
