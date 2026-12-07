;;; textprop-fill-region.el --- Synthetic docstring filling timings -*- lexical-binding: t; -*-

;; Set CENSUS_FILL to expand, fill, copy, or empty.  The copy workload
;; controls for creating a temporary buffer and inserting the source text.
(require 'easy-mmode)

(defconst textprop-fill-region-doc
  "Toggle a synthetic minor mode. This description contains several ordinary words, a few long identifiers, and enough material to wrap across multiple lines. With a prefix argument, enable the mode when the argument is positive and disable it otherwise. This is a local mode.")

(let ((mode (or (getenv "CENSUS_FILL") "fill"))
      (count 100)
      (start (float-time)))
  (cond
   ((equal mode "expand")
    (dotimes (_ count)
      (macroexpand (list 'define-minor-mode 'textprop-fill-region-mode
                         textprop-fill-region-doc
                         :init-value nil :lighter " Census"))))
   ((equal mode "fill")
    (dotimes (_ count)
      (with-temp-buffer
        (let ((fill-column 70))
          (insert textprop-fill-region-doc)
          (fill-region (point-min) (point-max))
          (goto-char (point-max))
          (unless (search-backward "\n" nil t)
            (error "Text did not wrap"))))))
   ((equal mode "copy")
    (dotimes (_ count)
      (with-temp-buffer (insert textprop-fill-region-doc))))
   ((not (equal mode "empty"))
    (error "Unknown CENSUS_FILL mode: %s" mode)))
  (princ (format "%s %.3f us/call (%d calls)\n"
                 mode (/ (* 1000000 (- (float-time) start)) count) count)))
