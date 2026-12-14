;;; par-mule-skk.el --- Binary search of the synthetic UTF-8 SKK dictionary -*- lexical-binding: t; -*-

(load (expand-file-name "../tools/ai/selfgate/skk-jisyo-fixture.el"
                        (file-name-directory load-file-name))
      nil t t)

(defun par-mule-skk-search (key okuri lo hi)
  "Exercise the same buffer operations without an external DDSKK installation."
  (while (> (- hi lo) 10000)
    (goto-char (+ lo (/ (- hi lo) 2)))
    (beginning-of-line)
    (let ((start (point)))
      (if (= start lo)
          (setq hi lo)
        (let ((middle (buffer-substring-no-properties start (1- (search-forward " ")))))
          (if (if okuri
                  (string< (encode-coding-string middle 'emacs-mule)
                           (encode-coding-string key 'emacs-mule))
                (string< (encode-coding-string key 'emacs-mule)
                         (encode-coding-string middle 'emacs-mule)))
              (setq hi start)
            (setq lo start))))))
  (goto-char (1- lo))
  (when (search-forward (concat "\n" key " /") hi t)
    (let ((words (split-string (buffer-substring-no-properties
                                (point) (1- (line-end-position))) "/")))
      ;; The default DDSKK selection returns the candidates before the
      ;; first okurigana-specific group.
      (when okuri
        (let ((rest words) (candidates nil))
          (while (and rest (not (string-prefix-p "[" (car rest))))
            (push (pop rest) candidates))
          (setq words (nreverse candidates))))
      words)))

(set-language-environment "Japanese")
(let* ((path (make-temp-file "par-mule-jisyo-" nil ".utf8"))
       (file (cons path 'utf-8))
       (ddskk (getenv "SELFGATE_DDSKK"))
       (queries '(("かんじ") ("せってい") ("てすとああ") ("にほんご") ("ほぞん")
                  ("ないみだし") ("わらu" . "う") ("なk" . "く") ("うごk" . "く")
                  ("ないk" . "く"))))
  (unwind-protect
      (progn
        (selfgate-skk-write-jisyo path t)
        (if ddskk
            (let ((load-path (cons (expand-file-name ddskk) load-path)))
              (require 'skk)
              (dolist (query queries)
                (prin1 (cons (car query) (selfgate-skk-search file (car query) (cdr query))))
                (terpri)))
          (with-temp-buffer
            (let ((coding-system-for-read 'utf-8) (case-fold-search nil))
              (insert-file-contents path)
              (goto-char (point-min))
              (let* ((ari (search-forward ";; okuri-ari entries.\n"))
                     (nasi (search-forward ";; okuri-nasi entries.\n"))
                     (ari-end (line-beginning-position 0)))
                (dolist (query queries)
                  (prin1 (cons (car query)
                               (par-mule-skk-search (car query) (cdr query)
                                                    (if (cdr query) ari nasi)
                                                    (if (cdr query) ari-end (point-max)))))
                  (terpri)))))))
    (delete-file path)))
