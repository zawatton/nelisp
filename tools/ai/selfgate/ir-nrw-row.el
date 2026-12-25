;;; ir-nrw-row.el --- Object search in a narrowed Org region -*- lexical-binding: t; -*-

(require 'org)
(require 'org-element)

(defvar selfgate-sink)

(defun selfgate-nrw-text ()
  "Synthetic Org text: prose lines, then one link at the end of the region."
  (let ((line "Plain prose line with some words and numbers 12345 but no markup here.\n"))
    (concat (apply #'concat (make-list 20 line))
            (apply #'concat (make-list 199 line))
            "Last line has a [[https://example.org/a][link]] in it.\n"
            (apply #'concat (make-list 20 line)))))

(defun selfgate-nrw (iterations)
  "Measure ITERATIONS searches of the object regexp in a narrowed region."
  (with-temp-buffer
    (insert (selfgate-nrw-text))
    (let* ((first (progn (goto-char (point-min)) (forward-line 20) (point)))
           (last (progn (forward-line 200) (point)))
           (link (save-excursion (goto-char first) (search-forward "[[https")
                                 (- (point) 7)))
           (step (byte-compile
                  (lambda ()
                    (goto-char (point-min))
                    (re-search-forward org-element--object-regexp nil t)))))
      (narrow-to-region first last)
      (unless (byte-code-function-p step)
        (error "Expected a byte-compiled search step"))
      (dotimes (_ iterations)
        (setq selfgate-sink (funcall step)))
      (when (and (> iterations 0)
                 (not (and (integerp selfgate-sink)
                           (= (match-beginning 0) link))))
        (error "Unexpected object search result: %S" selfgate-sink))
      (princ "IR-ROW-COMPLETE\n"))))
