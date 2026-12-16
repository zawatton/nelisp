;;; ir-orgcy-row.el --- Org global-cycle visibility parity row -*- lexical-binding: t; -*-
(require 'org)

(defconst orgcy-ir--expected-md5 "b375ba9ddb09c2388fd39b2b8809b1fa"
  "MD5 of the complete three-command visibility signature from GNU Emacs 31.1.")

(defun orgcy-ir--signature ()
  (save-excursion
    (goto-char (point-min))
    (let (rows)
      (dotimes (i 300)
        (unless (re-search-forward "^[*] " nil t)
          (error "Missing Org heading %d" i))
        (let ((heading (match-beginning 0))
              (body (progn (forward-line 1) (point))))
          (push (list i (and (invisible-p heading) t)
                      (and (invisible-p body) t)) rows)))
      (nreverse rows))))

(defun orgcy-ir--command ()
  (setq this-command 'org-global-cycle)
  (run-hooks 'pre-command-hook)
  (call-interactively #'org-global-cycle)
  (when (fboundp 'undo-auto--add-boundary) (undo-auto--add-boundary))
  (run-hooks 'post-command-hook)
  (setq last-command this-command))

(defun selfgate-orgcy (n)
  "Cycle Org visibility three times and compare all intermediate states to GNU."
  (with-temp-buffer
    (insert (orgcy-ir--fixture))
    (org-mode)
    (let ((before (orgcy-ir--signature)) states observed)
      (let ((this-command 'org-global-cycle) (last-command 'org-global-cycle))
        (dotimes (_ 3)
          (orgcy-ir--command)
          (push (orgcy-ir--signature) states)))
      (setq states (cons before (nreverse states)))
      (unless (equal (md5 (prin1-to-string states)) orgcy-ir--expected-md5)
        (error "Org cycle differs from GNU 31.1 visibility oracle"))
      (unless (cl-some (lambda (state) (not (equal state before))) (cdr states))
        (error "Org global cycle no-op: no visibility transition"))
      (let ((this-command 'org-global-cycle) (last-command 'org-global-cycle))
        (pcf-ir-request 0)
        (unwind-protect
            (dotimes (_ n)
              (dotimes (i 3)
                (orgcy-ir--command)
                (push (cons i (orgcy-ir--signature)) observed)))
          (pcf-ir-request 1)))
      (unless (or (= n 0)
                  (cl-loop for (i . state) in (nreverse observed)
                           always (equal state (nth (1+ i) states))))
        (error "Timed Org global cycles differed from the GNU intermediate states"))
      (princ "IR-ROW-COMPLETE\n"))))

(defun orgcy-ir--fixture ()
  (with-temp-buffer
    (dotimes (i 300)
      (insert (format "* Heading %03d\nBody %03d with *literal* text.\n" i i)))
    (buffer-string)))

(provide 'ir-orgcy-row)
;;; ir-orgcy-row.el ends here
