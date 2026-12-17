;;; ir-alfl-row.el --- Checked Python fontification workload -*- lexical-binding: t; -*-

(require 'python)
(require 'font-lock)
(require 'jit-lock)
(require 'cl-lib)

(defun selfgate-alfl-prepare ()
  "Build the fixed 3000-line Python font-lock fixture."
  (dotimes (i 300)
    (insert "@staticmethod\n")
    (insert (format "def sample_%03d(value: int = 42):\n" i))
    (insert "    \"\"\"A generated docstring.\"\"\"\n")
    (insert "    # synthetic comment with identifier and 123\n")
    (insert "    text = f\"value={value!r}\"\n")
    (insert "    if value is not None and isinstance(value, int):\n")
    (insert "        return [str(x) for x in range(value) if x % 2]\n")
    (insert "    else:\n")
    (insert "        raise ValueError(\"bad value\")\n")
    (insert "\n"))
  (python-mode)
  (let ((noninteractive nil)) (font-lock-mode 1))
  (font-lock-set-defaults))

(defun selfgate-alfl-face-runs ()
  "Return ordered nonempty face intervals over the fixture."
  (let ((p (point-min)) runs next)
    (while (< p (point-max))
      (setq next (next-single-property-change p 'face nil (point-max)))
      (push (list p next (get-text-property p 'face)) runs)
      (setq p next))
    (nreverse runs)))

(defun selfgate-alfl (n)
  "Fontify the fixed Python fixture N times and verify its output hashes."
  (let ((gc-cons-threshold most-positive-fixnum)
        (buffer (generate-new-buffer " *selfgate-alfl*")))
    (unwind-protect
        (with-current-buffer buffer
          (selfgate-alfl-prepare)
          (pcf-ir-request 0)
          (dotimes (pass n)
            (when (> pass 0)
              (font-lock-unfontify-buffer)
              (syntax-ppss-flush-cache (point-min)))
            (font-lock-ensure (point-min) (point-max)))
          (pcf-ir-request 1)
          (when (> n 0)
            (let* ((text (buffer-substring-no-properties (point-min) (point-max)))
                   (runs (selfgate-alfl-face-runs)))
              (unless (and (> (buffer-size) 0)
                           (= (line-number-at-pos (point-max)) 3001)
                           (cl-some (lambda (run)
                                      (let ((face (nth 2 run)))
                                        (or (eq face 'font-lock-comment-face)
                                            (eq face 'font-lock-string-face)
                                            (eq face 'font-lock-keyword-face)
                                            (and (listp face)
                                                 (or (memq 'font-lock-comment-face face)
                                                     (memq 'font-lock-string-face face)
                                                     (memq 'font-lock-keyword-face face))))))
                                    runs))
                (error "3000-line font-lock check failed: size=%d line=%d run-count=%d faces=%S"
                       (buffer-size) (line-number-at-pos (point-max))
                       (length runs) (delete-dups (mapcar #'caddr runs))))
              (princ (format "ALFL-RESULT %d %d %s %d %s\n"
                             (buffer-size) (line-number-at-pos (point-max))
                             (md5 text) (length runs)
                             (md5 (prin1-to-string runs))))))
          (princ "IR-ROW-COMPLETE\n"))
      (kill-buffer buffer))))

(provide 'ir-alfl-row)
;;; ir-alfl-row.el ends here
