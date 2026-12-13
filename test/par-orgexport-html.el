;;; par-orgexport-html.el --- Org HTML export parity -*- lexical-binding: t; -*-
(load (expand-file-name "../tools/ai/selfgate/ir-oxh-row.el"
                        (file-name-directory (or load-file-name buffer-file-name)))
      nil t)

(defun par-orgexport-html-normalize (html)
  "Canonicalize random Org anchor tokens in HTML, retaining link equality."
  (let ((start 0) (tokens nil) token (counter 0))
    (while (string-match "org[0-9a-f]\\{7\\}" html start)
      (setq token (match-string 0 html)
            start (match-end 0))
      (unless (member token tokens) (push token tokens)))
    (dolist (old (nreverse tokens))
      (setq counter (1+ counter))
      (let ((start 0) (new (format "orgfixed%04d" counter)))
        (while (string-match (regexp-quote old) html start)
          (setq html (replace-match new t t html)
                start (+ (match-beginning 0) (length new))))))
    html))

(let* ((html (selfgate-oxh-export))
       (normalized (par-orgexport-html-normalize html)))
  (unless (and (string-match-p "Overview" normalized)
               (string-match-p "https://example.invalid/reference" normalized)
               (string-match-p "href=\"#details\"" normalized)
               (string-match-p "id=\"details\"" normalized)
               (string-match-p "href=\"#orgfixed" normalized)
               (string-match-p "id=\"orgfixed" normalized))
    (error "Org export parity fixture missing expected content"))
  ;; Emit normalized bytes directly; the .gnu file is the GNU 31.1 golden.
  (princ normalized)
  (terpri))
