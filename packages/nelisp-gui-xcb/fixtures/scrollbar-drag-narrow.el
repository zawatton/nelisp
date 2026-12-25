;;; scrollbar-drag-narrow.el --- Scrollbar drag narrowing fixture -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

(defun nelisp-gui-scrollbar-fixture-narrow-buffer ()
  "Narrow the physical drag fixture to lines 101 through 200."
  (when (and buffer-file-name
             (string-match-p "long-buffer\\.txt\\'" buffer-file-name))
    (let ((start (save-excursion
                   (goto-char (point-min))
                   (forward-line 100)
                   (point)))
          (end (save-excursion
                 (goto-char (point-min))
                 (forward-line 200)
                 (point))))
      (narrow-to-region start end)
      (goto-char start)
      (princ (format "GUI-SCROLLBAR-TEST-NARROW|min=%d|max=%d|\n"
                     (point-min) (point-max))))))

(add-hook 'find-file-hook #'nelisp-gui-scrollbar-fixture-narrow-buffer)

(provide 'scrollbar-drag-narrow)
;;; scrollbar-drag-narrow.el ends here
