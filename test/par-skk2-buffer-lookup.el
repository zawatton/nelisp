;;; par-skk2-buffer-lookup.el --- Shared lookup and text access -*- lexical-binding: t; -*-
(let ((b (generate-new-buffer " *skk2-parity*")))
  (unwind-protect
      (progn
        (prin1 (list (eq b (get-buffer b))
                     (eq b (get-buffer " *skk2-parity*"))
                     (get-buffer " *skk2-absent*")))
        (terpri)
        (with-current-buffer b
          (insert "前\nかな /仮名/佳奈/\n後\n")
          ;; Leave the gap inside a multibyte line, then narrow around it.
          (goto-char 8)
          (insert "仮")
          (delete-char -1)
          (narrow-to-region 3 16)
          (goto-char (point-min))
          (let ((case-fold-search nil))
            (prin1 (list (search-forward "かな /" nil t)
                         (char-after)
                         (buffer-substring-no-properties 7 9)))
            (terpri))))
    (kill-buffer b))
  (prin1 (list (buffer-live-p (get-buffer b)) (get-buffer " *skk2-parity*")))
  (terpri))
