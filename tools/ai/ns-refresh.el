;;; ns-refresh.el --- refresh the digests of edited accepted name collisions -*- lexical-binding: t; -*-

;; Run by ns-refresh.sh from the top of the tree.  A collision key is
;; "KIND\tNAME\tFILES\tDIGEST"; editing one of the definitions changes only the
;; digest, which scripts/nl-ns-accepted.el (make ns-gate) and the
;; `pinned-collision' lines of tools/ns-inventory-baseline.txt (make
;; ns-inventory) both record.  Anything else -- a collision that appears, goes,
;; or moves to other files -- is a change to review, and nothing is written.

(require 'cl-lib)

(defun ns-refresh--id (key)
  "What KEY names apart from its digest: (KIND NAME FILES)."
  (let ((fields (split-string key "\t")))
    (list (nth 0 fields) (nth 1 fields) (nth 2 fields))))

(defun ns-refresh-plan (recorded current strict)
  "Compare the collision keys RECORDED in a ledger with the CURRENT ones.
Return (UPDATES . PROBLEMS): UPDATES lists (OLD-KEY . NEW-KEY) pairs that differ
in the digest alone.  STRICT says that a recorded collision which no longer
exists is a problem, as the gate treats it; otherwise it is one only when its
name still collides."
  (let ((stale (cl-remove-if (lambda (k) (member k current)) recorded))
        (fresh (cl-remove-if (lambda (k) (member k recorded)) current))
        (updates nil) (problems nil))
    (dolist (old stale)
      (let ((same (cl-remove-if-not (lambda (k) (equal (ns-refresh--id k) (ns-refresh--id old))) fresh)))
        (cond
         ((= (length same) 1)
          (push (cons old (car same)) updates)
          (setq fresh (delete (car same) fresh)))
         ((or strict (cl-some (lambda (k) (equal (nth 1 (ns-refresh--id k)) (nth 1 (ns-refresh--id old)))) fresh))
          (push (format "the collision of `%s' (%s) is gone or changed its files" (nth 1 (ns-refresh--id old)) (nth 0 (ns-refresh--id old)))
                problems)))))
    (dolist (new fresh)
      (push (format "`%s' is a new collision or has new files: %s" (nth 1 (ns-refresh--id new)) (nth 2 (ns-refresh--id new)))
            problems))
    (cons (nreverse updates) (nreverse problems))))

(defun ns-refresh--load-definitions (file)
  "Evaluate the definitions of the gate script FILE without running it."
  (with-temp-buffer
    (insert-file-contents file)
    (goto-char (point-min))
    (condition-case nil
        (while t
          (let ((form (read (current-buffer))))
            (when (and (consp form) (memq (car form) '(defun defconst defvar require)))
              (eval form t))))
      (end-of-file nil))))

(defun ns-refresh--collision-keys (keys)
  (cl-remove-if-not (lambda (k) (string-prefix-p "ns-collision" k)) keys))

(defun ns-refresh--file-keys (file regexp)
  "The strings REGEXP's first group matches in FILE."
  (with-temp-buffer
    (insert-file-contents file)
    (let (keys)
      (while (re-search-forward regexp nil t)
        (push (match-string 1) keys))
      (nreverse keys))))

(defun ns-refresh--write (file updates)
  "Replace each old key of UPDATES by its new one in FILE."
  (let ((coding-system-for-read 'utf-8-unix) (coding-system-for-write 'utf-8-unix))
    (with-temp-buffer
      (insert-file-contents file)
      (dolist (update updates)
        (goto-char (point-min))
        (unless (search-forward (car update) nil t) (error "ns-refresh: %s lost a key" file))
        (replace-match (cdr update) t t))
      (write-region (point-min) (point-max) file nil 'silent))))

(defun ns-refresh-run ()
  (ns-refresh--load-definitions "scripts/nl-ns-gate.el")
  (let* ((accepted-file "scripts/nl-ns-accepted.el")
         (inventory-file "tools/ns-inventory-baseline.txt")
         (keys (lambda (findings) (ns-refresh--collision-keys (mapcar #'nl-ns-finding-key findings))))
         (gate-current (funcall keys (nl-ns-gate--gated (nl-ns-check-files (nl-ns-gate--files) nil nl-ns-gate-baseline-file))))
         (gate-recorded (ns-refresh--collision-keys
                         (let (all) (maphash (lambda (k _) (push k all)) (plist-get (nl-ns-load-accepted accepted-file) :keys)) all))))
    ;; The inventory declares namespaces of its own, so it comes second.
    (ns-refresh--load-definitions "tools/nl-ns-inventory.el")
    (nl-ns-inventory--declare-overrides)
    (let* ((inventory-current (funcall keys (nl-ns-check-files (nl-ns-inventory--files))))
           (gate (ns-refresh-plan gate-recorded gate-current t))
           (inventory (ns-refresh-plan (ns-refresh--file-keys inventory-file "^pinned-collision \\(.+\\)$")
                                       inventory-current nil))
           (problems (delete-dups (append (cdr gate) (cdr inventory)))))
      (cond
       (problems
        (dolist (problem problems) (princ (format "ns-refresh: %s\n" problem)))
        (princ "ns-refresh: nothing written; review these, then edit the ledgers by hand\n")
        (kill-emacs 1))
       (t
        (when (car gate) (ns-refresh--write accepted-file (car gate)))
        (when (car inventory) (ns-refresh--write inventory-file (car inventory)))
        (let ((all (delete-dups (append (car gate) (car inventory)))))
          (dolist (update all)
            (princ (format "%s: %s -> %s\n" (nth 1 (split-string (car update) "\t"))
                           (car (last (split-string (car update) "\t"))) (car (last (split-string (cdr update) "\t"))))))
          (princ (format "ns-refresh: %d digest(s) refreshed\n" (length all)))))))))

(provide 'ns-refresh)
;;; ns-refresh.el ends here
