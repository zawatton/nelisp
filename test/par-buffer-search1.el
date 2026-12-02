;;; -*- lexical-binding: t; -*-
;; Check each search's returned position, point and integer match data.
(defun bs1-observe (search pattern from bound count)
  (goto-char from)
  (set-match-data nil)
  (let* ((result (funcall search pattern bound t count))
         (data (match-data t))
         (owner (car (last data))))
    (list result (point)
          (if (bufferp owner) (butlast data) data)
          (eq owner (current-buffer)))))

(dolist (multibyte '(nil t))
  (with-temp-buffer
    (set-buffer-multibyte multibyte)
    (let ((body (if multibyte "日本語" (unibyte-string 233 255 128)))
          (case-fold-search nil))
      (insert "ab\n" body "\nab\n" body "\nab")
      ;; The second match spans the gap left by this edit.
      (goto-char 9)
      (insert "X")
      (delete-region 9 10)
      ;; Warm the native cache so the count-one comparisons exercise it.
      (dotimes (_ 3)
        (goto-char (point-max))
        (re-search-backward "^a\\(b\\)" nil t))
      (dolist (spec '((search-forward "ab" 1 4 1)
                      (search-forward "ab" 1 2 1)
                      (search-backward "ab" 12 8 1)
                      (search-backward "ab" 12 9 1)
                      (re-search-backward "^a\\(b\\)" 12 8 1)
                      (re-search-backward "^a\\(b\\)" 12 9 1)
                      (search-forward "ab" 1 18 3)
                      (search-forward "ab" 1 16 3)
                      (search-backward "ab" 18 1 3)
                      (search-backward "ab" 18 8 2)
                      (search-backward "ab" 18 10 2)
                      (search-forward "ab" 18 8 -2)
                      (search-backward "ab" 1 12 -2)
                      (re-search-forward "^a\\(b\\)" 5 10 1)
                      (re-search-forward "^a\\(b\\)" 5 9 1)
                      (re-search-forward "^" 5 8 1)
                      (re-search-forward "^" 5 7 1)
                      (re-search-forward "^a\\(b\\)" 1 18 3)
                      (re-search-forward "^a\\(b\\)" 1 2 1)
                      (re-search-backward "^a\\(b\\)" 18 1 3)
                      (re-search-backward "^a\\(b\\)" 18 8 2)
                      (re-search-backward "^a\\(b\\)" 18 10 2)
                      (re-search-forward "^a\\(b\\)" 18 8 -2)
                      (re-search-backward "^a\\(b\\)" 1 12 -2)
                      (re-search-backward "a\\(b\\)\\'" 18 1 1)
                      (re-search-backward "a\\(b\\)\\'" 16 1 1)
                      (re-search-forward "\\`a\\(b\\)" 1 4 1)
                      (re-search-forward "\\`a\\(b\\)" 2 4 1)))
        (princ (format "%S %S %S\n" multibyte spec (apply #'bs1-observe spec))))
      (dolist (bound '(11 12))
        (princ (format "%S literal byte kind bound %d %S\n"
                       multibyte bound
                       (bs1-observe #'search-backward body 15 bound 1)))
        (princ (format "%S captured byte kind bound %d %S\n"
                       multibyte bound
                       (bs1-observe #'re-search-backward
                                    (concat "\\(" (regexp-quote body) "\\)")
                                    15 bound 1))))
      (goto-char 2)
      (let ((pattern "^b") (saved (match-data t)))
        (princ (format "%S looking-at away from bol %S\n"
                       multibyte (list (looking-at pattern) (equal saved (match-data t)))))
        (save-restriction
          (narrow-to-region 2 4)
          (princ (format "%S looking-at at narrowed bol %S\n"
                         multibyte (list (looking-at pattern)
                                         (match-beginning 0) (match-end 0)))))))))


(with-temp-buffer
  (let ((original (current-buffer))
        (other (generate-new-buffer " *bs1-other*")))
    (unwind-protect
        (progn
          (insert "日本語")
          (goto-char 2)
          (let ((before (copy-marker (point)))
                (after (copy-marker (point) t)))
            (princ
             (format "throw and insert %S\n"
                     (list (catch 'exit
                             (save-excursion
                               (insert "字")
                               (set-buffer other)
                               (throw 'exit 'thrown)))
                           (eq (current-buffer) original)
                           (point) (marker-position before)
                           (marker-position after) (buffer-string))))
            (goto-char 2)
            (princ
             (format "throw without excursion %S\n"
                     (list (catch 'exit
                             (insert "字")
                             (set-buffer other)
                             (throw 'exit 'thrown))
                           (eq (current-buffer) other)
                           (with-current-buffer original
                             (list (point) (marker-position before)
                                   (marker-position after))))))))
      (kill-buffer other))))
