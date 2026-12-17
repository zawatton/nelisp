;;; ir-alty-row.el --- Checked 800-key Org typing workload -*- lexical-binding: t; -*-

(load (expand-file-name "ir-gcl-row.el" (file-name-directory load-file-name)) nil t t)
(require 'cl-lib)
(require 'org-id)

(defun selfgate-alty-face-runs ()
  "Return ordered nonempty face intervals over the typing fixture."
  (let ((p (point-min)) runs next)
    (while (< p (point-max))
      (setq next (next-single-property-change p 'face nil (point-max)))
      (push (list p next (get-text-property p 'face)) runs)
      (setq p next))
    (nreverse runs)))

(defun selfgate-alty (n)
  "Type N batches of 800 characters into the prepared Org fixture."
  (let ((gc-cons-threshold most-positive-fixnum)
        (gc-cons-percentage 1.0)
        (org-id-track-globally nil)
        (enable-local-variables nil)
        (inhibit-message t)
        (file (make-temp-file "selfgate-alty-" nil ".org"))
        (base-size 0) (base-lines 0)
        buffer)
    (unwind-protect
        (progn
          (gc-growth-require)
          (gc-growth-fill file 48)
          (setq buffer (find-file-noselect file))
          (with-current-buffer buffer
            (buffer-enable-undo)
            (setq base-size (buffer-size)
                  base-lines (line-number-at-pos (point-max))))
          (pcf-ir-request 0)
          (dotimes (_ n)
            (with-current-buffer buffer
              (dotimes (i 800)
                (goto-char (point-max))
                (insert (if (= (% i 40) 39) "\n" "x")))))
          (pcf-ir-request 1)
          (when (> n 0)
            (with-current-buffer buffer
              (let* ((text (buffer-string))
                     (batch (apply #'string
                                   (cl-loop for i below 800
                                            collect (if (= (% i 40) 39) ?\n ?x))))
                     (suffix (mapconcat #'identity (make-list n batch) "")))
                (unless (and (= (- (point-max) (point-min)) (+ base-size (* 800 n)))
                             (= (line-number-at-pos (point-max)) (+ base-lines (* 20 n)))
                             (equal (substring text (- (length suffix))) suffix))
                  (error "800-key Org typing mismatch: size=%d expected=%d lines=%d expected-lines=%d tail=%S expected-tail=%S"
                         (buffer-size) (+ base-size (* 800 n))
                         (line-number-at-pos (point-max)) (+ base-lines (* 20 n))
                         (substring text (- (length suffix))) suffix))
                (let ((runs (selfgate-alty-face-runs)))
                  (princ (format "ALTY-RESULT %d %d %s %d %s\n"
                                 (buffer-size) (line-number-at-pos (point-max))
                                 (md5 text) (length runs)
                                 (md5 (prin1-to-string runs))))))))
          (princ "IR-ROW-COMPLETE\n"))
      (when (buffer-live-p buffer)
        (with-current-buffer buffer (set-buffer-modified-p nil))
        (kill-buffer buffer))
      (when (file-exists-p file) (delete-file file)))))

(provide 'ir-alty-row)
;;; ir-alty-row.el ends here
